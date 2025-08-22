# Brainfuck JIT

This is a JIT compiler for the Brainfuck programming language, written in OCaml. It compiles Brainfuck into x86_64 assembly code and executes it directly, allowing for fast execution of Brainfuck programs.

## Samples

The repository includes several sample Brainfuck programs to demonstrate the capabilities of the JIT compiler. These samples can be used to test the compiler and see how it handles various Brainfuck constructs.

For now, all the samples are from [here](https://brainfuck.org/). They are included in the `samples` directory.

## Optimisations

The program is currently able to optimize the following patterns:

- `[-]` set the cell to zero
- All the balanced loops that uses a counter decremented by one each iteration (e.g. additions, subtractions, copy,...)

On the Mandelbrot sample this allows for performance improvement when using the JIT but slow down interpreter:
| Type | Optimized | Time |
|------|-----------|------|
| Interpreted | No | ~47s |
| Interpreted | Yes | ~47.5s |
| JIT | No | ~5s |
| JIT | Yes | ~3.8s |
