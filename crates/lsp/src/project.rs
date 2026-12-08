//! Which program a file the editor opened belongs to, and where its files
//! are, with the editor's unsaved text in place of what is on disk.

use std::{
    collections::HashMap,
    path::{Component, Path, PathBuf},
};

use aja_frontend::{
    ast::Id,
    lexer::tokenize_source,
    module::{self, Root},
    parse::Parser,
    prelude, stdlib,
};

/// The root to check `path` (whose text is `text`) from, and its path from
/// there with `/` between directories.
///
/// A program's root is the directory of the file it is run from, and a
/// module's file is named by its path from there, so a module in a
/// directory below the root (`geo/shapes.aja`) imports its neighbours by
/// paths that start at the root (`import geo::util;`). With no `aja.toml`
/// to say where the root is, it is the nearest directory, from the file's
/// own up to the workspace folder it is in, from which every module the
/// file imports exists. `exists` says whether a file does, open in the
/// editor or on disk.
pub fn entry(
    path: &Path,
    text: &str,
    workspace: &[PathBuf],
    exists: impl Fn(&Path) -> bool,
) -> (PathBuf, String) {
    let dir = path.parent().unwrap_or(Path::new("/")).to_path_buf();
    let imports = imports(text);
    let stop = workspace
        .iter()
        .filter(|w| path.starts_with(w))
        .max_by_key(|w| w.components().count());
    let mut root = dir.clone();
    if !imports.is_empty() {
        let mut candidate = Some(dir.as_path());
        while let Some(c) = candidate {
            let found = |p: &[Id]| !p.is_empty() && exists(&c.join(module::file_name(p)));
            // `import a::b::item;` may name an item of the module `a::b`.
            if imports.iter().all(|i| found(i) || found(&i[..i.len() - 1])) {
                root = c.to_path_buf();
                break;
            }
            if stop.is_some_and(|s| s == c) {
                break;
            }
            candidate = c.parent();
        }
    }
    let rel = path.strip_prefix(&root).unwrap_or(path);
    let parts: Vec<String> = rel
        .components()
        .filter_map(|c| match c {
            Component::Normal(s) => Some(s.to_string_lossy().into_owned()),
            _ => None,
        })
        .collect();
    (root, parts.join("/"))
}

/// The paths of the modules `text` imports, other than the standard
/// library's, or none if it can't be parsed.
fn imports(text: &str) -> Vec<Vec<Id>> {
    let Ok(tokens) = tokenize_source(text, Default::default()) else {
        return Vec::new();
    };
    let Ok(program) = Parser::new(tokens.into_iter()).parse() else {
        return Vec::new();
    };
    program
        .imports
        .iter()
        .map(|i| i.path.iter().map(|(s, _)| s.clone()).collect::<Vec<Id>>())
        .filter(|p| p.first().is_some_and(|s| s != "std"))
        .collect()
}

/// A program's files: the editor's text for those it has open, and the
/// disk's for the rest.
pub struct Overlay<'a> {
    pub root: PathBuf,
    pub open: &'a HashMap<PathBuf, String>,
}

impl Root for Overlay<'_> {
    fn display(&self, file: &str) -> String {
        self.root.join(file).display().to_string()
    }

    fn read(&self, file: &str) -> Result<Option<String>, String> {
        let path = self.root.join(file);
        if let Some(text) = self.open.get(&path) {
            return Ok(Some(text.clone()));
        }
        module::Dir(self.root.clone()).read(file)
    }
}

/// A file on disk with the text of a standard library module, which is
/// built into the binary, so that an editor can open it: `<std>/io.aja` is
/// `io.aja` in a directory of the system's temporary one. `None` for a
/// path that isn't the standard library's, or if it can't be written.
pub fn library_file(display: &str) -> Option<PathBuf> {
    let file = display.strip_prefix("<std>/")?;
    let name = file.strip_suffix(".aja")?.replace('/', "::");
    write_cached(&format!("std/{file}"), stdlib::source(&name)?)
}

/// A file on disk with the prelude's text, as [`library_file`] makes.
pub fn prelude_file() -> Option<PathBuf> {
    write_cached("prelude.aja", prelude::source())
}

/// Write `text` to `name` in this version's directory of library files,
/// unless it is there already.
fn write_cached(name: &str, text: &str) -> Option<PathBuf> {
    let path = std::env::temp_dir()
        .join(format!("aja-lsp-{}", env!("CARGO_PKG_VERSION")))
        .join(name);
    if std::fs::read_to_string(&path).ok().as_deref() != Some(text) {
        std::fs::create_dir_all(path.parent()?).ok()?;
        std::fs::write(&path, text).ok()?;
    }
    Some(path)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_module_is_checked_from_the_root_its_imports_are_found_from() {
        let files = ["/w/main.aja", "/w/geo/shapes.aja", "/w/geo/util.aja"];
        let exists = |p: &Path| files.iter().any(|f| Path::new(f) == p);
        let ws = [PathBuf::from("/w")];
        let (root, rel) = entry(
            Path::new("/w/geo/shapes.aja"),
            "import geo::util;",
            &ws,
            exists,
        );
        assert_eq!(
            (root.as_path(), rel.as_str()),
            (Path::new("/w"), "geo/shapes.aja")
        );
        // An item of a module counts.
        let (root, _) = entry(
            Path::new("/w/geo/shapes.aja"),
            "import geo::util::area;",
            &ws,
            exists,
        );
        assert_eq!(root, Path::new("/w"));
        // With nothing found, or nothing imported, the file's own
        // directory.
        for text in ["import nowhere;", "fn main() {}", "import std::io;"] {
            let (root, rel) = entry(Path::new("/w/geo/shapes.aja"), text, &ws, exists);
            assert_eq!(
                (root.as_path(), rel.as_str()),
                (Path::new("/w/geo"), "shapes.aja")
            );
        }
    }

    #[test]
    fn library_files_have_the_library_text() {
        let path = library_file("<std>/io.aja").unwrap();
        assert_eq!(
            std::fs::read_to_string(path).unwrap(),
            stdlib::source("io").unwrap()
        );
        assert_eq!(library_file("/w/main.aja"), None);
    }
}
