# Aja for VS Code

Syntax highlighting for Aja, and the Aja language server (`aja lsp`):
errors as you type, hover, go to definition, references, completion after
a `.` or `::` and in imports, and the file's outline.

Highlighting comes from the grammar in `syntaxes/` and works without the
server. The server is the `aja` tool, which must be on your PATH (or set
`aja.server.path`):

```bash
cargo install --path crates/aja
```

After rebuilding `aja`, run **Aja: Restart Language Server** from the
command palette to pick up the new one without reloading the window. It
also brings the server back if it has stopped. Changing `aja.server.path`
restarts it on its own.

## Trying it

Run `npm install` here, open this folder in VS Code, and press F5. A
second VS Code window opens with the extension loaded; open an Aja
program there.

To install it for good, run `npm run package` and install the `.vsix` it
writes (Extensions view → … → Install from VSIX).

## Testing the grammar

```bash
npm test
```

This tokenizes chosen pieces of code with the tokenizer VS Code uses and
checks their scopes. It also checks that every example and standard
library file ends with nothing left open, since an unclosed string or
brace would colour the rest of a file wrongly.
