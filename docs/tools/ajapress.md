---
order: 3
description: How to write and build documentation pages with ajapress, the static site generator written in Aja.
---

# ajapress

ajapress turns a directory of Markdown pages into a static website: these
pages are made with it. It is written in Aja, in `ajapress/` at the top of
the repository.

## Building the docs

From the top of the repository:

```bash
aja ajapress/main.aja build docs
```

That writes the site into `docs/_site`, which you can open straight from
disk, since every link in it is relative. To look at it through a web
server instead:

```bash
aja ajapress/main.aja serve docs
```

That builds the site and serves it at `http://127.0.0.1:4000/`. It
watches the source directory and the theme with `fs::watch`, and when a
page, a file, or the theme changes, it builds the site again, and pages
open in a browser reload themselves. If a page can't be built (an `order`
that isn't a number, say), it says why, and the last site stays up until
the page is fixed.

`aja build ajapress/main.aja -o ajapress-bin` makes a native executable of
it, if you'd rather not compile it each time.

| Option | Does |
|---|---|
| `--out DIR` | Write the site into `DIR`, instead of `_site` in the source directory |
| `--theme DIR` | Use the theme in `DIR`, instead of the one `ajapress.conf` names |
| `--port N` | Serve on port `N`, instead of 4000 |

The output directory is replaced on each build. To keep a mistyped
`--out` from deleting something else, ajapress only replaces a directory
that is empty or that it made itself (it leaves a `.ajapress` file in it).

## Laying out a site

Each `.md` file becomes an `.html` page at the same place, and every other
file (images, say) is copied as it is. A directory is a section of the
sidebar, named by the title of its `index.md`:

```text
docs/
  ajapress.conf        the site's settings
  index.md             -> index.html, the home page
  getting-started.md   -> getting-started.html
  language/
    index.md           -> language/index.html, the section's page
    basics.md          -> language/basics.html
```

Files and directories whose names start with `_` or `.` are left out, so
`_site` and `_drafts` don't become pages.

### Settings

`ajapress.conf` holds `key = value` lines, and `#` comments:

```text
title = Aja
description = A small, statically typed programming language.
theme = ../ajapress/theme
```

- `title` is the site's name, shown at the top of every page.
- `description` goes in each page's `<meta name="description">`, unless
  the page gives its own.
- `theme` is the directory holding the theme, relative to the source
  directory. Without one, ajapress looks in `_theme`.

### Front matter

A page can start with settings of its own, between `---` lines:

```markdown
---
title: Structs, enums, and match
order: 2
description: Types of your own.
---

# Structs, enums, and `match`
```

| Key | Does |
|---|---|
| `title` | The page's name, in the sidebar and the browser tab. Without one, it is the text of the page's first `#` heading, or else made from the file name. |
| `order` | Where the page goes among those beside it: lower first. Pages without one come after those with one, by title. A section's `index.md` orders the section. |
| `description` | The page's description, for search engines. |

A page without a `#` heading gets one from its title.

## Writing pages

ajapress understands the parts of Markdown that documentation uses most.

### Blocks

- Headings, `#` to `######`. Each gets an `id` made from its text, so
  `## Front matter` can be linked to as `#front-matter`, and a `#` link
  that shows when you point at it. Second- and third-level headings make
  the "On this page" list.
- Paragraphs, separated by blank lines.
- Lists, with `-`, `*`, or `+`, or numbered `1.`; indent a line to the
  item's text to put it in the item, which is how lists nest:
  1. like this,
  2. and this.
- Block quotes, with `>`.
- Code, fenced by ```` ``` ```` or `~~~`, with the language after the
  opening fence. Aja (`aja`) and shell (`bash`) code is highlighted when
  the site is built.
- Tables, with a row of `---` under the header row; `:---`, `:---:`, and
  `---:` align a column left, center, or right.
- Rules, `---` on a line by itself.
- HTML: a line that starts with a tag starts a block that goes into the
  page as it is, up to the next blank line.

### Inline

| Write | To get |
|---|---|
| `*emphasis*` or `_emphasis_` | *emphasis* |
| `**strong**` | **strong** |
| `` `code` `` | `code` |
| `[a link](basics.md)` | [a link](../language/basics.md) |
| `![a picture](logo.svg)` | an image |
| `<https://example.com>` | <https://example.com> |
| `\*` | \*, and the same for other punctuation |
| `\` at the end of a line | a line break |

A link to another page's `.md` file goes to the page it becomes, so links
work both on the site and when reading the Markdown on GitHub. `_` only
marks emphasis at the edges of words, so `snake_case_names` stay as they
are.

Left out, for now: setext headings (underlined with `===`), indented code
blocks, reference links (`[text][ref]`), inline HTML, and footnotes.

## Themes

A theme is a directory with a `layout.html` and an `assets/` directory,
which is copied into the site as `assets/`. The layout is a page of HTML
with these slots, each written in double braces, `{{content}}`:

| Slot | Holds |
|---|---|
| `content` | The page, as HTML |
| `title`, `page_title` | The page's title, and that followed by the site's, for `<title>` |
| `site_title`, `description` | From the settings and front matter |
| `nav` | The sidebar's links, with the current page marked `aria-current="page"` |
| `toc` | The page's "On this page" list, or nothing |
| `pager` | Links to the pages before and after |
| `root` | The way back to the top of the site from the page, such as `../`, for links to `assets/` |

The default theme, in `ajapress/theme`, has light and dark colors. It
follows the system's setting until the reader picks one with the switch in
the top bar, and remembers the choice.
