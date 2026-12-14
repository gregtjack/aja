//! Ahead-of-time compilation: `aja build` turns a program into a native
//! executable.
//!
//! [`codegen`] compiles the program's bytecode to an object file with
//! Cranelift, and [`link`] has the system's linker join that with the
//! runtime ([`rt`], in the `aja-runtime` crate), which is built into `aja`
//! as a static library. The result is one file with nothing to install
//! beside it. See
//! `plans/aot.md` for where this is going.

use std::{
    path::{Path, PathBuf},
    process::Command,
};

pub mod codegen;
pub(crate) mod foreign;
pub use aja_runtime::{layout, meta, rt};

use crate::{diagnostic::Files, vm::Compiled};

/// The runtime, as a static library: the `aja-runtime` crate, built by
/// `build.rs` along with this compiler, so the two always agree.
static RUNTIME: &[u8] = include_bytes!(concat!(env!("OUT_DIR"), "/libaja_runtime.a"));
/// What tells this build of the runtime from any other.
const RUNTIME_ID: &str = env!("AJA_RUNTIME_ID");
/// The environment variable that names a runtime library to link with
/// instead.
const RUNTIME_LIB_VAR: &str = "AJA_RUNTIME_LIB";

/// Compile `program` to a native executable at `output`.
pub fn build(program: &Compiled, files: &Files, output: &Path) -> Result<(), String> {
    build_with(program, files, output, &LinkOptions::default())
}

#[derive(Default, clap::Args)]
pub struct LinkOptions {
    /// Library to link, e.g. -lraylib (repeatable)
    #[arg(short = 'l', value_name = "LIB")]
    pub libraries: Vec<String>,
    /// Search directory for libraries (repeatable)
    #[arg(short = 'L', value_name = "DIR")]
    pub library_dirs: Vec<PathBuf>,
    /// Search directory for C headers (repeatable)
    #[arg(short = 'I', value_name = "DIR")]
    pub includes: Vec<PathBuf>,
}

pub fn build_with(
    program: &Compiled,
    files: &Files,
    output: &Path,
    options: &LinkOptions,
) -> Result<(), String> {
    let object = codegen::compile(program, files)?;
    link(&object, output, &program.foreign, options)
}

/// Link `object` with the runtime into an executable at `output`.
fn link(
    object: &[u8],
    output: &Path,
    bindings: &[foreign::Binding],
    options: &LinkOptions,
) -> Result<(), String> {
    let runtime = runtime_lib()?;
    // Next to the output, so two builds at once can't share it.
    let mut object_path = output.as_os_str().to_owned();
    object_path.push(format!(".{}.{OBJECT_EXTENSION}", std::process::id()));
    let object_path = PathBuf::from(object_path);
    std::fs::write(&object_path, object)
        .map_err(|e| format!("could not write {}: {e}", object_path.display()))?;

    let source = object_path.with_extension("c");
    if !bindings.is_empty() {
        if let Err(e) = std::fs::write(&source, foreign::source(bindings)) {
            let _ = std::fs::remove_file(&object_path);
            return Err(format!("could not write {}: {e}", source.display()));
        }
    }
    let sources = if bindings.is_empty() {
        None
    } else {
        Some(source.as_path())
    };
    let (mut cc, made) = linker(&object_path, sources, &runtime, output, options);
    let result = cc.output();
    for path in made.iter().map(PathBuf::as_path).chain(sources) {
        let _ = std::fs::remove_file(path);
    }
    let _ = std::fs::remove_file(&object_path);
    let result = result.map_err(|e| format!("could not run the linker ({cc:?}): {e}"))?;
    if !result.status.success() {
        // MSVC's tools write their errors to standard output.
        let stderr = String::from_utf8_lossy(&result.stderr).into_owned()
            + &String::from_utf8_lossy(&result.stdout);
        if sources.is_some()
            && ((stderr.contains("fatal error:")
                && (stderr.contains("file not found")
                    || stderr.contains("No such file or directory")))
                || stderr.contains("Cannot open include file"))
        {
            return Err(format!("C header not found: install the library's headers or pass -I <directory> before the Aja source file.\n{}", stderr.trim_end()));
        }
        return Err(format!("the linker failed:\n{}", stderr.trim_end()));
    }
    Ok(())
}

/// What an object file's name ends with, for the system's linker.
const OBJECT_EXTENSION: &str = if cfg!(windows) { "obj" } else { "o" };

/// The C compiler, set up to compile `source` (the program's C bridges) if
/// there is one and link it, `object` and `runtime` into an executable at
/// `output`, and the files it will make along the way, to remove.
#[cfg(not(windows))]
fn linker(
    object: &Path,
    source: Option<&Path>,
    runtime: &Path,
    output: &Path,
    options: &LinkOptions,
) -> (Command, Vec<PathBuf>) {
    let mut cc = Command::new(std::env::var_os("CC").unwrap_or_else(|| "cc".into()));
    cc.arg(object);
    if let Some(source) = source {
        cc.arg(source).args([
            "-O2",
            "-Werror=implicit-function-declaration",
            "-Werror=int-conversion",
            "-Werror=incompatible-pointer-types",
        ]);
        for dir in &options.includes {
            cc.arg("-I").arg(dir);
        }
    }
    cc.arg(&runtime).arg("-o").arg(output);
    for dir in &options.library_dirs {
        cc.arg("-L").arg(dir);
        // Shared libraries such as Raylib use @rpath on macOS. `aja run`
        // puts the executable in a temporary directory, away from the library.
        if let Ok(path) = dir.canonicalize() {
            cc.args(["-Xlinker", "-rpath", "-Xlinker"]).arg(path);
        }
    }
    // Apple Clang doesn't search Homebrew's prefix by default. Search it
    // after explicit -I and -L paths, only for programs with C bindings.
    #[cfg(target_os = "macos")]
    if source.is_some() {
        let prefix = std::env::var_os("HOMEBREW_PREFIX")
            .map(PathBuf::from)
            .unwrap_or_else(|| {
                if cfg!(target_arch = "aarch64") {
                    PathBuf::from("/opt/homebrew")
                } else {
                    PathBuf::from("/usr/local")
                }
            });
        if prefix.join("include").is_dir() {
            cc.arg("-isystem").arg(prefix.join("include"));
        }
        if prefix.join("lib").is_dir() {
            cc.arg("-L").arg(prefix.join("lib"));
        }
    }
    for lib in &options.libraries {
        cc.arg(format!("-l{lib}"));
    }
    // Keep only what the program can reach of the runtime, then what
    // the Rust standard library needs.
    if cfg!(target_os = "macos") {
        cc.args(["-Wl,-dead_strip", "-lSystem", "-lc", "-lm"]);
    } else {
        cc.args(["-Wl,--gc-sections", "-lpthread", "-ldl", "-lm", "-lc"]);
    }
    (cc, Vec::new())
}

/// The Windows version: MSVC's `cl`, the one `CC` names or else the one
/// Visual Studio installed, with what it needs in its environment.
/// `-l` libraries are `.lib` files.
#[cfg(windows)]
fn linker(
    object: &Path,
    source: Option<&Path>,
    runtime: &Path,
    output: &Path,
    options: &LinkOptions,
) -> (Command, Vec<PathBuf>) {
    let mut cc = match std::env::var_os("CC") {
        Some(cc) => Command::new(cc),
        None => cc::windows_registry::find(env!("AJA_TARGET"), "cl.exe")
            .unwrap_or_else(|| Command::new("cl")),
    };
    cc.arg("/nologo").arg(object);
    let mut made = Vec::new();
    if let Some(source) = source {
        // The bridges' object file goes beside them, not in the
        // working directory.
        let compiled = source.with_extension("c.obj");
        let mut to = std::ffi::OsString::from("/Fo");
        to.push(&compiled);
        made.push(compiled);
        // Calling an undeclared function, and mixing up integers and
        // pointers or pointers of different types, are errors.
        cc.arg(source)
            .arg(to)
            .args(["/std:c11", "/O2", "/MD", "/we4013", "/we4047", "/we4133"]);
        for dir in &options.includes {
            cc.arg("/I").arg(dir);
        }
    }
    let mut exe = std::ffi::OsString::from("/Fe");
    exe.push(output);
    cc.arg(runtime).arg(exe).arg("/link");
    for dir in &options.library_dirs {
        let mut path = std::ffi::OsString::from("/LIBPATH:");
        path.push(dir);
        cc.arg(path);
    }
    // The C and maths libraries are in the C runtime, so the `-lm` a
    // Unix build needs is ignored here.
    for lib in options.libraries.iter().filter(|lib| !["c", "m"].contains(&lib.as_str())) {
        cc.arg(format!("{lib}.lib"));
    }
    // Keep only what the program can reach of the runtime, then what the
    // Rust standard library and the runtime's dependencies call.
    cc.args(["/OPT:REF", "/OPT:ICF"]).args([
        "kernel32.lib",
        "advapi32.lib",
        "ntdll.lib",
        "userenv.lib",
        "ws2_32.lib",
        "dbghelp.lib",
        "synchronization.lib",
        "bcrypt.lib",
        // The C runtime, as Rust links it.
        "msvcrt.lib",
    ]);
    (cc, made)
}

/// A file holding the runtime library, for the linker: the one
/// `AJA_RUNTIME_LIB` names, or a copy of the one built into `aja`, written
/// to the system's temporary directory the first time it is needed and
/// whenever it has gone.
fn runtime_lib() -> Result<PathBuf, String> {
    if let Some(path) = std::env::var_os(RUNTIME_LIB_VAR) {
        return Ok(PathBuf::from(path));
    }
    let extension = if cfg!(windows) { "lib" } else { "a" };
    let path = std::env::temp_dir().join(format!("aja-runtime-{RUNTIME_ID}.{extension}"));
    let complete =
        |path: &Path| std::fs::metadata(path).is_ok_and(|m| m.len() == RUNTIME.len() as u64);
    if !complete(&path) {
        // Written under another name and then renamed, so the linker of
        // another `aja build` never sees half of it.
        let partial = path.with_extension(format!("{}.partial", std::process::id()));
        let written = std::fs::write(&partial, RUNTIME).and_then(|()| std::fs::rename(&partial, &path));
        if let Err(e) = written {
            let _ = std::fs::remove_file(&partial);
            // Windows can't replace a file another build's linker has
            // open, but then that build has written it already.
            if !complete(&path) {
                return Err(format!(
                    "could not write the runtime library to {}: {e}",
                    path.display()
                ));
            }
        }
    }
    Ok(path)
}
