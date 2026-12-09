//! Completion in `import` declarations, from the files themselves: an
//! `import` is usually being written before the program it is in can be
//! checked, so this needs nothing checked.
//!
//! - `import ` offers `std` and the modules and directories at the
//!   program's root;
//! - `import geo::` offers the modules and directories in `geo/`, and the
//!   `pub` items of the module `geo` if there is one (`import geo::area;`
//!   imports an item);
//! - `import std::` offers the standard library's modules;
//! - `import geo::shapes::{Rect, ` offers the `pub` items of
//!   `geo::shapes` not listed yet.

use std::{
    collections::{BTreeMap, HashMap},
    path::{Path, PathBuf},
};

use aja_frontend::{
    ast::{Definition, Id, Source, TypeParam, Variable},
    lexer::tokenize_source,
    module,
    parse::Parser,
    stdlib,
};
use lsp_types::{CompletionItem, CompletionItemKind};

/// Where in an `import` the cursor is.
#[derive(Debug, PartialEq)]
pub enum Context {
    /// In its path, `import geo::sh`: the segments before the one being
    /// written.
    Path(Vec<String>),
    /// In its braces, `import geo::shapes::{Rect, ar`: the module's path,
    /// and the names listed before the one being written.
    Items(Vec<String>, Vec<String>),
}

/// Where in an `import` the cursor is, given the text of its line up to
/// the cursor, or `None` if it isn't in one.
pub fn context(line: &str) -> Option<Context> {
    let rest = line.trim_start().strip_prefix("import")?;
    if !rest.starts_with(char::is_whitespace) || rest.contains(['}', ';']) {
        return None;
    }
    let is_name = |s: &str| s.chars().all(|c| c.is_alphanumeric() || c == '_');
    let segments = |path: &str| -> Option<Vec<String>> {
        let parts: Vec<String> = path.split("::").map(|s| s.trim().to_string()).collect();
        parts.iter().all(|p| is_name(p)).then_some(parts)
    };
    match rest.split_once('{') {
        Some((path, listed)) => {
            let module = segments(path.trim().strip_suffix("::")?)?;
            if module.iter().any(String::is_empty) {
                return None;
            }
            let mut listed: Vec<String> = listed.split(',').map(|s| s.trim().to_string()).collect();
            listed.pop();
            Some(Context::Items(module, listed))
        }
        None => {
            let mut path = segments(rest.trim_start())?;
            path.pop();
            if path.iter().any(String::is_empty) {
                return None;
            }
            Some(Context::Path(path))
        }
    }
}

/// What can be written at `context`, in a program whose root is `root`
/// and whose file being edited is `main`, with the editor's text for the
/// files in `open`.
pub fn completions(
    context: &Context,
    root: &Path,
    main: &Path,
    open: &HashMap<PathBuf, String>,
) -> Vec<CompletionItem> {
    let files = Files { root, main, open };
    match context {
        Context::Path(prefix) => {
            let mut items = match prefix.first().map(String::as_str) {
                None => {
                    let mut items = files.modules_in(&[]);
                    items.insert(0, module_item("std", "the standard library".into()));
                    items
                }
                Some("std") => library_modules(&prefix[1..]),
                Some(_) => files.modules_in(prefix),
            };
            if !prefix.is_empty() {
                items.extend(files.items_of(prefix, &[]));
            }
            items
        }
        Context::Items(module, listed) => files.items_of(module, listed),
    }
}

/// A module, or a directory of them.
fn module_item(name: &str, detail: String) -> CompletionItem {
    CompletionItem {
        label: name.to_string(),
        kind: Some(CompletionItemKind::MODULE),
        detail: Some(detail),
        ..Default::default()
    }
}

/// The standard library's modules whose paths after `std::` start with
/// `prefix`: the segment after it of each.
fn library_modules(prefix: &[String]) -> Vec<CompletionItem> {
    let mut names = BTreeMap::new();
    for (name, _) in stdlib::MODULES {
        // The intrinsics are only for the standard library itself.
        if *name == stdlib::NATIVE {
            continue;
        }
        let parts: Vec<&str> = name.split("::").collect();
        if parts.len() > prefix.len() && parts[..prefix.len()] == *prefix {
            let next = parts[prefix.len()];
            let whole = parts.len() == prefix.len() + 1;
            let detail = match whole {
                true => format!("std::{name}"),
                false => "directory".into(),
            };
            names.entry(next.to_string()).or_insert(detail);
        }
    }
    names
        .into_iter()
        .map(|(name, detail)| module_item(&name, detail))
        .collect()
}

/// A program's files, on disk or open in the editor.
struct Files<'a> {
    root: &'a Path,
    main: &'a Path,
    open: &'a HashMap<PathBuf, String>,
}

impl Files<'_> {
    /// The modules and directories of modules in the directory `prefix`
    /// names, from the root: those a path that goes on from `prefix` can
    /// name. The file being edited is left out, since importing it would be
    /// a cycle.
    fn modules_in(&self, prefix: &[String]) -> Vec<CompletionItem> {
        let dir = prefix
            .iter()
            .fold(self.root.to_path_buf(), |d, s| d.join(s));
        let mut names = BTreeMap::new();
        let mut add = |path: &Path, is_dir: bool| {
            let name = if is_dir {
                path.file_name()
            } else {
                if path.extension().is_none_or(|e| e != "aja") || path == self.main {
                    return;
                }
                path.file_stem()
            };
            let Some(name) = name.and_then(|n| n.to_str()) else {
                return;
            };
            let is_name = !name.is_empty()
                && !name.starts_with(|c: char| c.is_ascii_digit())
                && name.chars().all(|c| c.is_alphanumeric() || c == '_');
            if !is_name || name == "std" && prefix.is_empty() {
                return;
            }
            let what = if is_dir { "directory" } else { "module" };
            // A module and a directory can share a name; the module is
            // what an import of the name means.
            let detail = names.entry(name.to_string()).or_insert(what.to_string());
            if !is_dir {
                *detail = "module".to_string();
            }
        };
        if let Ok(entries) = std::fs::read_dir(&dir) {
            for entry in entries.flatten() {
                let path = entry.path();
                let is_dir = path.is_dir();
                if !is_dir || has_modules(&path, 3) {
                    add(&path, is_dir);
                }
            }
        }
        for path in self.open.keys().filter(|p| p.parent() == Some(&dir)) {
            add(path, false);
        }
        names
            .into_iter()
            .map(|(name, detail)| module_item(&name, detail))
            .collect()
    }

    /// The text of the module at `path`, if there is one.
    fn text(&self, path: &[String]) -> Option<String> {
        if path.first().is_some_and(|s| s == "std") {
            if path.len() < 2 || path[1..].join("::") == stdlib::NATIVE {
                return None;
            }
            return stdlib::source(&path[1..].join("::")).map(String::from);
        }
        let ids: Vec<Id> = path.iter().map(|s| Id::from(s.as_str())).collect();
        let file = self.root.join(module::file_name(&ids));
        match self.open.get(&file) {
            Some(text) => Some(text.clone()),
            None => std::fs::read_to_string(file).ok(),
        }
    }

    /// The `pub` functions and types of the module at `path`, other than
    /// those `listed`, with how each is declared.
    fn items_of(&self, path: &[String], listed: &[String]) -> Vec<CompletionItem> {
        let Some(text) = self.text(path) else {
            return Vec::new();
        };
        let Ok(tokens) = tokenize_source(&text, Source::MAIN) else {
            return Vec::new();
        };
        let Ok(program) = Parser::new(tokens.into_iter()).parse() else {
            return Vec::new();
        };
        let mut items: Vec<CompletionItem> = program
            .definitions
            .iter()
            .filter_map(|def| {
                let (name, kind, detail) = match def {
                    Definition::Function {
                        public: true,
                        name,
                        type_params,
                        params,
                        rtype,
                        ..
                    } => {
                        let ret = rtype.as_ref().map_or(String::new(), |t| format!(" -> {t}"));
                        let detail = format!(
                            "fn {name}{}({}){ret}",
                            generics(type_params),
                            params
                                .iter()
                                .map(Variable::to_string)
                                .collect::<Vec<_>>()
                                .join(", ")
                        );
                        (name, CompletionItemKind::FUNCTION, detail)
                    }
                    Definition::Const {
                        public: true,
                        name,
                        t,
                        ..
                    } => (
                        name,
                        CompletionItemKind::CONSTANT,
                        match t {
                            Some(t) => format!("const {name}: {t}"),
                            None => format!("const {name}"),
                        },
                    ),
                    Definition::Struct {
                        public: true,
                        name,
                        type_params,
                        ..
                    } => (
                        name,
                        CompletionItemKind::STRUCT,
                        format!("struct {name}{}", generics(type_params)),
                    ),
                    Definition::Enum {
                        public: true,
                        name,
                        type_params,
                        ..
                    } => (
                        name,
                        CompletionItemKind::ENUM,
                        format!("enum {name}{}", generics(type_params)),
                    ),
                    _ => return None,
                };
                (!listed.iter().any(|l| l == name.as_str())).then(|| CompletionItem {
                    label: name.to_string(),
                    kind: Some(kind),
                    detail: Some(detail),
                    ..Default::default()
                })
            })
            .collect();
        items.sort_by(|a, b| a.label.cmp(&b.label));
        items
    }
}

/// A definition's type parameters as declared: `<K: Hash, V>`, or nothing.
fn generics(params: &[TypeParam]) -> String {
    if params.is_empty() {
        return String::new();
    }
    let params: Vec<String> = params
        .iter()
        .map(|p| {
            let bounds: Vec<&str> = p.bounds.iter().map(|(b, _)| b.as_str()).collect();
            match bounds.is_empty() {
                true => p.name.to_string(),
                false => format!("{}: {}", p.name, bounds.join(" + ")),
            }
        })
        .collect();
    format!("<{}>", params.join(", "))
}

/// Whether `dir` holds an Aja file, at most `depth` directories down.
fn has_modules(dir: &Path, depth: u32) -> bool {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return false;
    };
    entries.flatten().any(|e| {
        let path = e.path();
        if path.is_dir() {
            depth > 1 && has_modules(&path, depth - 1)
        } else {
            path.extension().is_some_and(|e| e == "aja")
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn path(parts: &[&str]) -> Context {
        Context::Path(parts.iter().map(|s| s.to_string()).collect())
    }

    #[test]
    fn finds_where_in_an_import_the_cursor_is() {
        assert_eq!(context("import "), Some(path(&[])));
        assert_eq!(context("import ge"), Some(path(&[])));
        assert_eq!(context("  import geo::"), Some(path(&["geo"])));
        assert_eq!(
            context("import geo::shapes::ar"),
            Some(path(&["geo", "shapes"]))
        );
        assert_eq!(
            context("import geo::shapes::{Rect, ar"),
            Some(Context::Items(
                vec!["geo".into(), "shapes".into()],
                vec!["Rect".into()]
            ))
        );
        for line in [
            "importer",
            "let x = 1;",
            "import geo;",
            "import a::{b}",
            "import geo:",
        ] {
            assert_eq!(context(line), None, "{line}");
        }
    }

    #[test]
    fn offers_the_standard_librarys_modules() {
        let labels: Vec<String> = library_modules(&[]).into_iter().map(|i| i.label).collect();
        assert!(labels.contains(&"io".to_string()), "{labels:?}");
        assert!(!labels.contains(&stdlib::NATIVE.to_string()));
    }
}
