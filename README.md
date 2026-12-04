# My IMP extension
Simple imperative language, also know as IMP, is a Turing complete imperative language that uses states to kepp track of data. It has basic operations for integers, booleans and updating the state. In this project I have extended IMP to add Asymmetric constrained CoRoutines.

CoRoutines are computational routines that can be suspended and returned to - meaning once you leave the CoRoutine body its local variables and instruction pointer are saved, then you can re-enter it at a later point in your program.

CoIMP interpreter
=================

Files
-----
CoIMP.hs        Haskell interpreter and Parsec source parser
example.coimp   Example source program

Dependencies
------------
- GHC
- containers
- parsec

Compile
-------
ghc -Wall CoIMP.hs -o coimp

Run
---
./coimp example.coimp

Syntax overview
---------------
Coroutine images are declared before the main program:

CoRoutine ImageName {
    accept [arg1, arg2];
    command;
    command
}

Commands:
    x := 12
    x := x + 1
    f := construct ImageName
    enter f(1, x) into result
    enter f()
    yield x accept [nextArg]
    yield x
    if x < 10 then { ... } else { ... }
    while x < 10 do { ... }
    skip

Expressions:
    Integer literals, variables, +, -, *
    true, false, not, and, or, ==, <
    finished frameName

Notes
-----
- Argument expressions are evaluated in the caller's environment.
- Their values are assigned positionally to the frame's expected argument names.
- Each frame has a private integer store and frame-name-to-ID store.
- The image store and frame store are global.
- A yield with 'accept [...]' suspends the frame; a yield without 'accept'
  completes it.
- A coroutine that reaches the end of its body without yielding is an error.
- The parser uses lowercase command keywords except for the image keyword
  'CoRoutine'.
- This implementation uses strict '<' as the comparison operator.

The interpreter prints the final main stores and all allocated coroutine frames.
