---
order: 1
---

# Getting started

Aja is written in Rust, so building it needs a Rust toolchain. A Nix flake
(`flake.nix`, with `.envrc` for direnv) gives a shell with Rust and
`rust-analyzer`.

```bash
cargo build --release
```

That builds the `aja` tool, in `target/release/aja`. Compiling to a native
executable also needs a C compiler, `cc`, to link.

## Your first program

Save this as `hello.aja`:

```aja
fn main() {
    let name = "world";
    println("Hello, {name}!");
}
```

Then run it:

```bash
aja run hello.aja
```

Execution starts at `fn main`, which takes no parameters. Its value isn't
printed, so use `println` for output.

## The `aja` tool

| Command | What it does |
|---|---|
| `aja run main.aja [args]` | Compiles the program to a native executable, runs it, and removes it afterwards |
| `aja build main.aja [-o out]` | Compiles the program to a native executable and keeps it |
| `aja check main.aja` | Type-checks the program and the modules it imports, and prints the errors |
| `aja test main.aja [filter]` | Runs the `test` blocks in the program and its modules |
| `aja repl` | Starts an interactive session |
| `aja lsp` | Starts the language server, for an editor to run |
| `aja main.aja [args]` | Runs the program on the bytecode interpreter |

## Editors

`editors/vscode` is a VS Code extension with syntax highlighting and the
language server. For other editors, point the LSP client at the command
`aja lsp` for `.aja` files. It gives diagnostics as you type, hover,
go to definition, find references, completion, and the file's outline.
