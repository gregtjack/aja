//! The standard library, written in Aja and built into the binary, so it
//! works with nothing to install.
//!
//! Its modules are imported like any other, by paths that start with
//! `std`: `import std::io;` is `stdlib/io.aja`. Most are written on the
//! intrinsics in `std::native` (`native.aja`), which only the standard
//! library can import. `std::raylib` uses external C bindings instead.

/// Each module's path after `std::`, and its source.
pub const MODULES: &[(&str, &str)] = &[
    ("channel", include_str!("channel.aja")),
    ("collections", include_str!("collections.aja")),
    ("env", include_str!("env.aja")),
    ("fs", include_str!("fs.aja")),
    ("http", include_str!("http.aja")),
    ("io", include_str!("io.aja")),
    ("math", include_str!("math.aja")),
    (NATIVE, include_str!("native.aja")),
    ("net", include_str!("net.aja")),
    ("random", include_str!("random.aja")),
    ("raylib", include_str!("raylib.aja")),
    ("task", include_str!("task.aja")),
    ("testing", include_str!("testing.aja")),
    ("time", include_str!("time.aja")),
];

/// The path of the module of intrinsics, after `std::`.
pub const NATIVE: &str = "native";

/// C adapters shipped with the standard library. Like the Aja sources,
/// these are embedded so programs need only the external library installed.
pub fn c_header(name: &str) -> Option<&'static str> {
    match name {
        "aja_raylib.h" => Some(include_str!("aja_raylib.h")),
        _ => None,
    }
}

/// The source of the module `std::<name>`.
pub fn source(name: &str) -> Option<&'static str> {
    MODULES.iter().find(|(n, _)| *n == name).map(|(_, s)| *s)
}

/// How a module's file is shown in messages: `<std>/io.aja`.
pub fn display(name: &str) -> String {
    format!("<std>/{}.aja", name.replace("::", "/"))
}
