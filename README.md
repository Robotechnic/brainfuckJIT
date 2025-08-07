# Brainfuck JIT

This is a JIT compiler for the Brainfuck programming language, written in OCaml. It compiles Brainfuck into x86_64 assembly code and executes it directly, allowing for fast execution of Brainfuck programs.

## Samples

The repository includes several sample Brainfuck programs to demonstrate the capabilities of the JIT compiler. These samples can be used to test the compiler and see how it handles various Brainfuck constructs.

For now, all the samples are from [here](https://brainfuck.org/). They are included in the `samples` directory.

## Optimisations

This is still a WIP and it doesn't work yet because the semantics of some optimisations are not well implemented yet.
The goal is to get rid of the most loops as possible and to inline the rest of the code as much as possible.
