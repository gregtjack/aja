---
title: Editors
order: 2
---

# Editors

## VS Code

`editors/vscode` in the repository is a VS Code extension with syntax
highlighting and the language server. Its README covers installation.

## Other editors

For any editor with a Language Server Protocol client, configure it to
run this command for `.aja` files:

```bash
aja lsp
```

## Features

- Diagnostics as you type, including errors in imported files that aren't
  open.
- Hover: the type of an expression, or a function's signature.
- Go to definition and find references for variables, functions, types,
  fields, variants, and methods. Standard library definitions open
  read-only.
- Completion of fields and methods after `.`, module items after `::`,
  enum variants, and module paths in `import`.
- A document outline of functions, tests, types, and methods.

The server uses the editor's unsaved text. There's no formatter yet.
