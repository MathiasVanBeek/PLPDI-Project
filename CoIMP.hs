{-# LANGUAGE DeriveDataTypeable #-}

-- CoIMP: an IMP interpreter extended with stateful, resumable coroutines.
--
-- Dependencies:
--   containers
--   parsec
--
-- Compile with:
--   ghc -Wall CoIMP.hs -o coimp
--
-- Run with:
--   ./coimp example.coimp
--
-- The parser accepts programs in the syntax illustrated at the end of this file.

module Main where

import Control.Monad (foldM, unless, when)
import Data.Data (Data)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import System.Environment (getArgs)
import Text.Parsec hiding (State)
import Text.Parsec.String (Parser, parseFromFile)
import Text.Parsec.Expr
import qualified Text.Parsec.Token as Tok
import Text.Parsec.Language (emptyDef)

--------------------------------------------------------------------------------
-- Abstract syntax
--------------------------------------------------------------------------------

type Numb = Integer
type Loc = String
type ImageId = String
type FrameId = Int

data AExp
    = ANum Numb
    | ALoc Loc
    | IMPAdd AExp AExp
    | IMPSub AExp AExp
    | IMPMul AExp AExp
    deriving (Eq, Show, Data)

data BExp
    = IMPFalse
    | IMPTrue
    | IMPEq AExp AExp
    | IMPLt AExp AExp                 -- strict less-than
    | IMPNeg BExp
    | IMPAnd BExp BExp
    | IMPOr BExp BExp
    | BFinished Loc
    deriving (Eq, Show, Data)

data Com
    = Skip
    | IMPAssign Loc AExp
    | N Com Com
    | IMPIfThEl BExp Com Com
    | IMPWhile BExp Com
    | Construct Loc ImageId
    | Enter Loc [AExp] (Maybe Loc)
    | Yield AExp (Maybe [Loc])
    deriving (Eq, Show, Data)

data Image = Image
    { imageInitialArgs :: [Loc]
    , imageBody        :: Com
    } deriving (Eq, Show)

data Status = Accepting | Running | Finished
    deriving (Eq, Show)

data Env = Env
    { intStore     :: Map Loc Numb
    , frameIdStore :: Map Loc FrameId
    } deriving (Eq, Show)

data Frame = Frame
    { frameImage       :: ImageId
    , frameContinuation :: Com
    , frameLocalEnv    :: Env
    , frameExpectedArgs :: [Loc]
    , frameStatus      :: Status
    } deriving (Eq, Show)

data World = World
    { imageStore :: Map ImageId Image
    , frameStore :: Map FrameId Frame
    , nextFrameId :: FrameId
    } deriving (Eq, Show)

data YieldResult
    = Suspended Numb
    | Completed Numb
    deriving (Eq, Show)

type Runtime a = Either String a

emptyEnv :: Env
emptyEnv = Env Map.empty Map.empty

emptyWorld :: World
emptyWorld = World Map.empty Map.empty 0

--------------------------------------------------------------------------------
-- Small utilities
--------------------------------------------------------------------------------

lookupInt :: Env -> Loc -> Runtime Numb
lookupInt env x =
    case Map.lookup x (intStore env) of
        Just n  -> Right n
        Nothing -> Left ("Runtime error: integer variable '" ++ x ++ "' is uninitialised")

setInt :: Env -> Loc -> Numb -> Env
setInt env x n = env { intStore = Map.insert x n (intStore env) }

setFrameName :: Env -> Loc -> FrameId -> Env
setFrameName env name fid =
    env { frameIdStore = Map.insert name fid (frameIdStore env) }

hasDuplicates :: Ord a => [a] -> Bool
hasDuplicates xs = length xs /= Map.size (Map.fromList [(x, ()) | x <- xs])

lookupFrameId :: Env -> Loc -> Runtime FrameId
lookupFrameId env name =
    case Map.lookup name (frameIdStore env) of
        Just fid -> Right fid
        Nothing  -> Left ("Runtime error: frame variable '" ++ name ++ "' is undefined")

lookupFrame :: World -> FrameId -> Runtime Frame
lookupFrame world fid =
    case Map.lookup fid (frameStore world) of
        Just fr -> Right fr
        Nothing -> Left ("Runtime error: frame identifier " ++ show fid ++ " does not exist")

putFrame :: World -> FrameId -> Frame -> World
putFrame world fid fr = world { frameStore = Map.insert fid fr (frameStore world) }

-- Turn a sequence AST into a list. This makes it straightforward to save the
-- complete residual program, including loop/conditional context, at a yield.
flatten :: Com -> [Com]
flatten Skip = []
flatten (N c1 c2) = flatten c1 ++ flatten c2
flatten c = [c]

sequenceOf :: [Com] -> Com
sequenceOf [] = Skip
sequenceOf [c] = c
sequenceOf (c:cs) = N c (sequenceOf cs)

--------------------------------------------------------------------------------
-- Expression evaluation
--------------------------------------------------------------------------------

evalAExp :: Env -> AExp -> Runtime Numb
evalAExp _   (ANum n) = Right n
evalAExp env (ALoc x) = lookupInt env x
evalAExp env (IMPAdd a b) = do
    x <- evalAExp env a
    y <- evalAExp env b
    pure (x + y)
evalAExp env (IMPSub a b) = do
    x <- evalAExp env a
    y <- evalAExp env b
    pure (x - y)
evalAExp env (IMPMul a b) = do
    x <- evalAExp env a
    y <- evalAExp env b
    pure (x * y)

evalBExp :: World -> Env -> BExp -> Runtime Bool
evalBExp _     _   IMPFalse = Right False
evalBExp _     _   IMPTrue  = Right True
evalBExp _     env (IMPEq a b) = (==) <$> evalAExp env a <*> evalAExp env b
evalBExp _     env (IMPLt a b) = (<)  <$> evalAExp env a <*> evalAExp env b
evalBExp world env (IMPNeg b) = not <$> evalBExp world env b
evalBExp world env (IMPAnd b1 b2) = do
    x <- evalBExp world env b1
    if x then evalBExp world env b2 else Right False
evalBExp world env (IMPOr b1 b2) = do
    x <- evalBExp world env b1
    if x then Right True else evalBExp world env b2
evalBExp world env (BFinished name) = do
    fid <- lookupFrameId env name
    fr <- lookupFrame world fid
    pure (frameStatus fr == Finished)

--------------------------------------------------------------------------------
-- Image registration and frame construction
--------------------------------------------------------------------------------

registerImages :: World -> [(ImageId, Image)] -> Runtime World
registerImages = foldM addImage
  where
    addImage world (name, img)
        | Map.member name (imageStore world) =
            Left ("Runtime error: coroutine image '" ++ name ++ "' is declared more than once")
        | hasDuplicates (imageInitialArgs img) =
            Left ("Runtime error: image '" ++ name ++ "' has duplicate initial argument names")
        | otherwise = Right (world
            { imageStore = Map.insert name img (imageStore world) })

constructFrame :: World -> Env -> Loc -> ImageId -> Runtime (World, Env)
constructFrame world env frameName imgName = do
    img <- case Map.lookup imgName (imageStore world) of
        Just i  -> Right i
        Nothing -> Left ("Runtime error: coroutine image '" ++ imgName ++ "' is undefined")
    let fid = nextFrameId world
        fr = Frame
            { frameImage = imgName
            , frameContinuation = imageBody img
            , frameLocalEnv = emptyEnv
            , frameExpectedArgs = imageInitialArgs img
            , frameStatus = Accepting
            }
        world' = world
            { frameStore = Map.insert fid fr (frameStore world)
            , nextFrameId = fid + 1
            }
        env' = setFrameName env frameName fid
    pure (world', env')

--------------------------------------------------------------------------------
-- Main-program execution (yield is not legal in the main program)
--------------------------------------------------------------------------------

execMain :: World -> Env -> Com -> Runtime (World, Env)
execMain world env Skip = Right (world, env)
execMain world env (IMPAssign x a) = do
    n <- evalAExp env a
    pure (world, setInt env x n)
execMain world env (N c1 c2) = do
    (world1, env1) <- execMain world env c1
    execMain world1 env1 c2
execMain world env (IMPIfThEl b c1 c2) = do
    test <- evalBExp world env b
    execMain world env (if test then c1 else c2)
execMain world env loop@(IMPWhile b body) = do
    test <- evalBExp world env b
    if test
        then do
            (world1, env1) <- execMain world env body
            execMain world1 env1 loop
        else Right (world, env)
execMain world env (Construct name img) = constructFrame world env name img
execMain world env (Enter name args resultName) = do
    (world1, value) <- enterFrame world env name args
    let env1 = maybe env (\x -> setInt env x value) resultName
    pure (world1, env1)
execMain _ _ (Yield _ _) = Left "Runtime error: yield may only execute inside a coroutine frame"

--------------------------------------------------------------------------------
-- Coroutine execution
--------------------------------------------------------------------------------

-- Execute a frame until it yields. The list of pending commands is the
-- continuation. Rewriting a true while-loop as body : loop : rest preserves
-- the loop context if a yield occurs anywhere inside its body.
runCoroutine
    :: World
    -> FrameId
    -> Env
    -> [Com]
    -> Runtime (World, Env, YieldResult)

runCoroutine _ _ _ [] =
    Left "Runtime error: coroutine reached the end of its body without yielding"

runCoroutine world fid env (command:rest) =
    case command of
        Skip -> runCoroutine world fid env rest

        IMPAssign x a -> do
            n <- evalAExp env a
            runCoroutine world fid (setInt env x n) rest

        N c1 c2 ->
            runCoroutine world fid env (flatten c1 ++ flatten c2 ++ rest)

        IMPIfThEl b c1 c2 -> do
            test <- evalBExp world env b
            let selected = if test then c1 else c2
            runCoroutine world fid env (flatten selected ++ rest)

        loop@(IMPWhile b body) -> do
            test <- evalBExp world env b
            if test
                then runCoroutine world fid env (flatten body ++ [loop] ++ rest)
                else runCoroutine world fid env rest

        Construct name img -> do
            (world1, env1) <- constructFrame world env name img
            runCoroutine world1 fid env1 rest

        Enter name args resultName -> do
            -- Save the parent's residual AST before entering the child. The
            -- parent remains Running while the child executes.
            parent <- lookupFrame world fid
            let parent' = parent
                    { frameLocalEnv = env
                    , frameContinuation = sequenceOf rest
                    , frameStatus = Running
                    }
                worldSaved = putFrame world fid parent'
            (world1, value) <- enterFrame worldSaved env name args
            let env1 = maybe env (\x -> setInt env x value) resultName
            -- The child may have changed the global frame store. Keep that
            -- updated world and resume the parent with its updated local env.
            runCoroutine world1 fid env1 rest

        Yield a nextArgs -> do
            case nextArgs of
                Just names | hasDuplicates names ->
                    Left "Runtime error: a yield accept-list contains duplicate variable names"
                _ -> Right ()
            value <- evalAExp env a
            fr <- lookupFrame world fid
            let status' = case nextArgs of
                    Just _  -> Accepting
                    Nothing -> Finished
                expected' = maybe [] id nextArgs
                continuation' = case nextArgs of
                    Just _  -> sequenceOf rest
                    Nothing -> Skip
                fr' = fr
                    { frameContinuation = continuation'
                    , frameLocalEnv = env
                    , frameExpectedArgs = expected'
                    , frameStatus = status'
                    }
                world' = putFrame world fid fr'
                outcome = case nextArgs of
                    Just _  -> Suspended value
                    Nothing -> Completed value
            Right (world', env, outcome)

-- Enter a frame from the supplied caller environment. Argument expressions
-- are evaluated by the caller, then their values are bound in the frame's
-- private integer store. The caller's local stores are not shared with it.
enterFrame :: World -> Env -> Loc -> [AExp] -> Runtime (World, Numb)
enterFrame world callerEnv frameName args = do
    fid <- lookupFrameId callerEnv frameName
    fr <- lookupFrame world fid
    unless (frameStatus fr == Accepting) $
        Left ("Runtime error: frame '" ++ frameName ++ "' is not accepting (status: "
              ++ show (frameStatus fr) ++ ")")
    values <- mapM (evalAExp callerEnv) args
    let expected = frameExpectedArgs fr
    unless (length values == length expected) $
        Left ("Runtime error: frame '" ++ frameName ++ "' expects "
              ++ show (length expected) ++ " argument(s), but received "
              ++ show (length values))
    let boundStore = foldl
            (\store (name, value) -> Map.insert name value store)
            (intStore (frameLocalEnv fr))
            (zip expected values)
        localEnv' = (frameLocalEnv fr) { intStore = boundStore }
        frRunning = fr { frameLocalEnv = localEnv', frameStatus = Running }
        worldRunning = putFrame world fid frRunning
        initialCommands = flatten (frameContinuation fr)
    (worldFinished, _finalEnv, outcome) <-
        runCoroutine worldRunning fid localEnv' initialCommands
    let returned = case outcome of
            Suspended n -> n
            Completed n -> n
    pure (worldFinished, returned)

--------------------------------------------------------------------------------
-- Parser
--------------------------------------------------------------------------------

lexer :: Tok.TokenParser ()
lexer = Tok.makeTokenParser style
  where
    style = emptyDef
        { Tok.commentLine = "--"
        , Tok.commentStart = "{-"
        , Tok.commentEnd = "-}"
        , Tok.identStart = letter
        , Tok.identLetter = alphaNum <|> char '_'
        , Tok.reservedNames =
            [ "CoRoutine", "accept", "construct", "enter", "into"
            , "yield", "if", "then", "else", "while", "do"
            , "true", "false", "not", "and", "or", "finished", "skip"
            ]
        , Tok.reservedOpNames = ["+", "-", "*", "==", "<", ":="]
        }

identifier :: Parser String
identifier = Tok.identifier lexer

reserved :: String -> Parser ()
reserved = Tok.reserved lexer

reservedOp :: String -> Parser ()
reservedOp = Tok.reservedOp lexer

parens :: Parser a -> Parser a
parens = Tok.parens lexer

braces :: Parser a -> Parser a
braces = Tok.braces lexer

brackets :: Parser a -> Parser a
brackets = Tok.brackets lexer

commaSep :: Parser a -> Parser [a]
commaSep = Tok.commaSep lexer

semi :: Parser String
semi = Tok.semi lexer

integer :: Parser Integer
integer = Tok.integer lexer

whiteSpace :: Parser ()
whiteSpace = Tok.whiteSpace lexer

parseAExp :: Parser AExp
parseAExp = buildExpressionParser table atom
  where
    table =
        [ [binary "*" IMPMul AssocLeft]
        , [binary "+" IMPAdd AssocLeft, binary "-" IMPSub AssocLeft]
        ]
    binary name constructor assoc =
        Infix (reservedOp name >> pure constructor) assoc
    atom =
        (ANum <$> integer)
        <|> (ALoc <$> identifier)
        <|> parens parseAExp

parseBExp :: Parser BExp
parseBExp = buildExpressionParser table atom
  where
    table =
        [ [Prefix (reserved "not" >> pure IMPNeg)]
        , [Infix (reserved "and" >> pure IMPAnd) AssocRight]
        , [Infix (reserved "or" >> pure IMPOr) AssocRight]
        ]
    atom =
        (reserved "true" >> pure IMPTrue)
        <|> (reserved "false" >> pure IMPFalse)
        <|> try (reserved "finished" >> (BFinished <$> identifier))
        <|> try (parens parseBExp)
        <|> try comparison
    comparison = do
        left <- parseAExp
        (do reservedOp "=="
            right <- parseAExp
            pure (IMPEq left right))
          <|> (do reservedOp "<"
                  right <- parseAExp
                  pure (IMPLt left right))

parseVars :: Parser [Loc]
parseVars = brackets (commaSep identifier)

parseArgs :: Parser [AExp]
parseArgs = parens (commaSep parseAExp)

parseBlock :: Parser Com
parseBlock = braces parseCommandSequence

parseCommandSequence :: Parser Com
parseCommandSequence = do
    whiteSpace
    commands <- sepBy1 parseCommand semi
    whiteSpace
    pure (sequenceOf commands)

parseCommand :: Parser Com
parseCommand =
    parseIf
    <|> parseWhile
    <|> parseYield
    <|> try parseEnter
    <|> try parseConstruct
    <|> parseAssignment
    <|> (reserved "skip" >> pure Skip)
  where
    parseIf = do
        reserved "if"
        condition <- parseBExp
        reserved "then"
        yesBranch <- parseBlock
        reserved "else"
        noBranch <- parseBlock
        pure (IMPIfThEl condition yesBranch noBranch)

    parseWhile = do
        reserved "while"
        condition <- parseBExp
        reserved "do"
        body <- parseBlock
        pure (IMPWhile condition body)

    parseYield = do
        reserved "yield"
        value <- parseAExp
        next <- optionMaybe (reserved "accept" >> parseVars)
        pure (Yield value next)

    parseEnter = do
        reserved "enter"
        frameName <- identifier
        args <- parseArgs
        resultName <- optionMaybe (reserved "into" >> identifier)
        pure (Enter frameName args resultName)

    parseConstruct = do
        frameName <- identifier
        reservedOp ":="
        reserved "construct"
        imgName <- identifier
        pure (Construct frameName imgName)

    parseAssignment = do
        name <- identifier
        reservedOp ":="
        value <- parseAExp
        pure (IMPAssign name value)

parseImage :: Parser (ImageId, Image)
parseImage = do
    reserved "CoRoutine"
    name <- identifier
    body <- braces $ do
        reserved "accept"
        initial <- parseVars
        semi
        commands <- parseCommandSequence
        pure (Image initial commands)
    pure (name, body)

parseProgram :: Parser ([(ImageId, Image)], Com)
parseProgram = do
    whiteSpace
    images <- many (try (parseImage <* optional semi <* whiteSpace))
    mainCommand <- parseCommandSequence
    eof
    pure (images, mainCommand)

--------------------------------------------------------------------------------
-- Running a parsed program
--------------------------------------------------------------------------------

runProgram :: ([(ImageId, Image)], Com) -> Runtime (World, Env)
runProgram (images, mainCommand) = do
    world <- registerImages emptyWorld images
    execMain world emptyEnv mainCommand

main :: IO ()
main = do
    args <- getArgs
    case args of
        [fileName] -> do
            parsed <- parseFromFile parseProgram fileName
            case parsed of
                Left parseError -> putStrLn (show parseError)
                Right program ->
                    case runProgram program of
                        Left runtimeError -> putStrLn runtimeError
                        Right (world, env) -> do
                            putStrLn "Program completed successfully."
                            putStrLn ("Main integer store: " ++ show (intStore env))
                            putStrLn ("Main frame-name store: " ++ show (frameIdStore env))
                            putStrLn "Coroutine frames:"
                            mapM_ printFrame (Map.toList (frameStore world))
        _ -> putStrLn "Usage: coimp <source-file>"
  where
    printFrame (fid, fr) = do
        putStrLn ("  Frame " ++ show fid ++ " (image " ++ frameImage fr ++ "):")
        putStrLn ("    status: " ++ show (frameStatus fr))
        putStrLn ("    expected arguments: " ++ show (frameExpectedArgs fr))
        putStrLn ("    integer store: " ++ show (intStore (frameLocalEnv fr)))
        putStrLn ("    frame-name store: " ++ show (frameIdStore (frameLocalEnv fr)))
        putStrLn ("    continuation: " ++ show (frameContinuation fr))

--------------------------------------------------------------------------------
-- Example source program
--------------------------------------------------------------------------------
--
-- CoRoutine Range {
--     accept [current, limit, step];
--     while current < limit do {
--         yield current accept [];
--         current := current + step
--     };
--     yield -1
-- }
--
-- CoRoutine Add {
--     accept [a, b];
--     while true do {
--         yield a + b accept [a, b]
--     }
-- }
--
-- g := construct Range;
-- enter g(2, 8, 2) into first;
-- enter g() into second;
-- enter g() into third;
-- enter g() into finishedValue;
-- adder := construct Add;
-- enter adder(2, 3) into sum1;
-- enter adder(10, 7) into sum2
--
-- Expected main integer store:
--   first=2, second=4, third=6, finishedValue=-1, sum1=5, sum2=17
