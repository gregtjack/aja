---
title: The aja command
order: 1
---

# The `aja` command

All of Aja's tooling is in one command, `aja`.

| Command | Does |
|---------|------|
| `aja run main.aja [args]` | Compiles the program to native code, runs it with `args`, and cleans up afterwards |
| `aja build main.aja [-o name]` | Compiles the program to a standalone executable and keeps it |
| `aja check main.aja` | Checks the program for mistakes, without running it |
| `aja test main.aja [filter]` | Runs the program's tests, those that start tasks in many schedules (see [Tests](../language/testing.md)) |
| `aja main.aja [args]` | Runs the program on the interpreter |
| `aja repl`, or just `aja` | Starts an interactive session |
| `aja lsp` | Starts the language server, for your editor (see [Editors](editors.md)) |

Each command takes the program's entry file, the one with `main`, and
loads the modules it imports.

## Running programs

`aja run main.aja` compiles the program to native code and runs it.
`aja main.aja` runs it on the interpreter, which starts slightly sooner
but runs slower. Both behave the same.

Arguments after the file name, including flags, go to the program, which
reads them with [`std::env::args()`](../library/env.md):

```bash
aja run server.aja --port 9000
```

## Building executables

```bash
aja build main.aja -o myprogram
./myprogram
```

`aja build` produces a self-contained executable that runs without Aja
installed. Without `-o`, it's named after the source file.

A compiled program runs its tasks on one OS thread per core. Set
`AJA_THREADS` to use another number: `AJA_THREADS=1 ./myprogram` runs
every task on one thread, in the same order each run, as the VM does.
In a program that declares C functions, `main` always runs on the
process's main thread, where window systems want their calls, and the
tasks it spawns run on the other threads too.

Set `AJA_GC=trace` to print a line to standard error for each minor
collection (a task collecting its own heap), with its mark, sweep, and drop
times, what it promoted, and how much garbage it freed; a line for each
stop for major work (`start`, `slice`, `end`) with its time and the old
generation's size; and a line for each lazy sweep of old garbage.

`aja run` and `aja build` need a C compiler, `cc`, for linking (see
[Getting started](../getting-started.md#install-aja)).

## Checking

`aja check` type-checks the program and its modules and reports every
error, without running anything. It prints nothing if there are none.
`run`, `build`, and `test` run the same checks first.

Errors are colored in a terminal; set `NO_COLOR=1` to disable color.

## The REPL

`aja repl`, or `aja` alone, starts an interactive session that evaluates
expressions and statements:

```text
> let xs = [3, 1, 2]
> xs.sort()
[1, 2, 3]
> "hello".to_upper()
"HELLO"
```

Each input is one line. `help` lists the commands; `exit` or `quit`
leaves. The REPL can't define functions or types, or import modules.
