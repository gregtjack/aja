---
title: std::fs
order: 4
---

# `std::fs`

Files and directories.

```aja
import std::fs;
import std::io;

fn main() -> Result<void, io::Error> {
    fs::write("notes.txt", "one\ntwo\n")?;
    for line in fs::read_lines("notes.txt")? {
        println(line);
    }
    fs::remove_file("notes.txt")
}
```

Paths are strings, relative to the working directory unless they begin
with `/`. Each function opens and closes the file itself.

## Reading and writing

| Function | Does |
|----------|------|
| `read_to_string(path)` | `Result<str, io::Error>`: the whole file, which must be UTF-8 text |
| `read_bytes(path)` | `Result<Array<u8>, io::Error>`: the whole file, as raw bytes |
| `read_lines(path)` | `Result<List<str>, io::Error>`: its lines, without their line endings |
| `write(path, text)` | Makes the file hold `text`, creating it or replacing what it had |
| `write_bytes(path, bytes)` | Makes the file hold `bytes`, creating it or replacing what it had |
| `append(path, text)` | Adds `text` to the end of the file, creating it if needed |
| `copy(from, to)` | Copies a file, replacing any file at `to` |
| `rename(from, to)` | Moves or renames a file or directory |
| `remove_file(path)` | Deletes a file |

## Directories

| Function | Does |
|----------|------|
| `read_dir(path)` | `Result<List<str>, io::Error>`: the names in a directory, sorted |
| `create_dir(path)` | Makes a directory, whose parent must exist |
| `create_dir_all(path)` | Makes a directory and any missing parents; fine if it exists |
| `remove_dir(path)` | Deletes an empty directory |
| `remove_dir_all(path)` | Deletes a directory and everything in it |

`read_dir` returns names, not paths: use `"{dir}/{name}"`.

## Information

| Function | Gives |
|----------|-------|
| `exists(path)` | Whether anything is there |
| `is_file(path)`, `is_dir(path)` | Whether a file, or a directory, is there |
| `size(path)` | `Result<int, io::Error>`: a file's size in bytes |

`exists`, `is_file`, and `is_dir` never fail; an inaccessible path counts
as not existing.

## Watching for changes

`fs::watch(path)` watches a file, or a directory tree, for changes.

```aja
import std::fs;
import std::io;

fn main() -> Result<void, io::Error> {
    let watcher = fs::watch("docs")?;
    println("watching {watcher.path}");
    for changes in watcher {
        for c in changes {
            println("{c}");      // modified docs/index.md
        }
    }
    Ok(void)
}
```

| Function or method | Gives |
|--------------------|-------|
| `watch(path)` | `Result<Watcher, io::Error>`; fails with `NotFound` if nothing is at `path` |
| `watcher.next()` | `Option<List<Change>>`: what changed since last time, waiting until something has; `None` once closed |
| `for changes in watcher` | Each batch of changes, until the watcher is closed |
| `watcher.close()` | Stops watching |
| `watcher.path` | The path being watched |

Each `Change` has a `path`, starting with the watched path, and a
`kind`: `ChangeKind::Created`, `ChangeKind::Modified`, or
`ChangeKind::Removed`. It shows as `modified docs/index.md`.

A path appears once per batch, with its changes since the previous batch
combined: a file created and then written is `Created`, and one created
and then deleted is omitted. An editor's save may take several steps that
arrive in separate batches.

`next` blocks only the calling task. Changes are detected within about
200 ms by scanning the watched tree, so watching a very large tree has a
cost.
