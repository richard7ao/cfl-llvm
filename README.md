# While Language LLVM Backend

An LLVM IR code generator for the While programming language. Compiles While programs to LLVM intermediate representation, enabling native code generation via the LLVM toolchain. Also includes a Fun language compiler targeting LLVM.

## Features

- **LLVM IR Generation** — Emits valid `.ll` files from While/Fun source programs
- **Fun Language** — Extended language with functions, recursion, and higher-order constructs
- **Native Compilation** — Generated IR compiles to native binaries via `llc` + `gcc`
- **Test Suite** — Factorial, Fibonacci, Mandelbrot set, Towers of Hanoi

## Tech Stack

| Component | Technology |
|-----------|-----------|
| Language | Scala 3 (Ammonite) |
| Target | LLVM IR |
| Toolchain | LLVM (`lli`, `llc`), GCC |

## Project Structure

```
cfl-llvm/
└── cw5/
    ├── cw05.sc         # LLVM IR code generator
    ├── cw02.sc         # Parser (dependency)
    ├── cw03copy.sc     # JVM compiler (reference)
    ├── fact.fun/.ll    # Factorial (Fun language)
    ├── hanoi.fun/.ll   # Towers of Hanoi
    ├── sqr.fun/.ll     # Square function
    └── mand.fun/.ll    # Mandelbrot set renderer
```

## Usage

```bash
amm cw5/cw05.sc          # Generate LLVM IR
lli output.ll             # Interpret with LLVM
llc -filetype=obj out.ll  # Compile to object file
gcc out.o -o out           # Link to native binary
```

## Context

Compilers and Formal Languages coursework at King's College London (6CCS3CFL). The LLVM backend is the final stage of a five-stage compiler pipeline: lexer → parser → AST → JVM code generation → LLVM backend.
