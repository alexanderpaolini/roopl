# ROOPL: Rust Object Oriented Programming Language

> Note: This language is not a mirror or an extension of Rust, but merely a project written in the Rust programming language.

ROOPL, as specified in the name, an object oriented programming language. As such, it allows the programmer to use common OOP practices.

The language specification can be found [here](./docs/spec.pdf)

## The Structure of This Repository

This repository is structured in the following way:

```txt
- README.md -- This file...
- docs/ ------ The language specification docs
- rooplc/ ---- The ROOPL compiler
```

## LLVM backend

From `rooplc/`, with Rust and Clang installed:

```sh
cargo run -- test/native.rp --emit-llvm native.ll --emit-x86 native.s
```

The backend is in `rooplc/src/llvm.rs`. It lowers the resolved AST to textual
LLVM IR; Clang performs x86-64 code generation. Either output flag can be used
independently. Without them, the compiler still performs front-end checks only.

The executable entry point is `static Main.main(): int` with no parameters.
Supported features are `int` (64-bit), `float` (64-bit), `boolean`, initialized
local variables, assignment, arithmetic, comparisons, short-circuit `&&` / `||`,
`if` / `else`, `for`, returns, and static method calls including recursion and
calls across imported classes. Void methods are supported. Integer addition,
subtraction, and multiplication wrap; invalid signed division/remainder traps.
The entry result is converted to a 32-bit process status.

Objects, fields, inheritance, strings, and instance methods produce explicit
unsupported-feature errors. This backend does not implement the entire language
specification or add an interpreter.

Assembly targets x86-64 for the compiler host's operating system. For example,
on macOS the sample can be linked and run with:

```sh
clang -arch x86_64 native.s -o native
./native
echo $? # 120: factorial(5)
```

Running that executable on Apple Silicon requires Rosetta. The `.ll` file can
also be compiled by Clang for the host architecture. `cargo test` includes
native execution checks and an x86 assembly/object check; those tests require
Clang and the `file` utility.
