use std::{
    io::{self, Write},
    path::{Path, PathBuf},
    process::ExitCode,
};

use aja::{
    aot,
    ast::{self, Statement},
    check, diagnostic,
    diagnostic::Diagnostic,
    lexer, module,
    parse::Parser,
    vm,
    vm::{value::Value, Compiler, Vm},
};

#[derive(clap::Parser)]
#[command(version, about, long_about = None)]
#[command(args_conflicts_with_subcommands = true)]
struct Cli {
    #[command(subcommand)]
    command: Option<Command>,
    /// Source file, to run on the bytecode interpreter (with no file, and
    /// no command, starts the REPL)
    file: Option<PathBuf>,
    /// Arguments for the program, which `std::env::args` gives it
    #[arg(trailing_var_arg = true, allow_hyphen_values = true)]
    args: Vec<String>,
}

#[derive(clap::Subcommand)]
enum Command {
    /// Compile a program to a native executable
    Build {
        #[command(flatten)]
        link: aot::LinkOptions,
        /// Source file
        file: PathBuf,
        /// Where to write the executable (default: the file's name without
        /// `.aja`, in the current directory)
        #[arg(short, long)]
        output: Option<PathBuf>,
    },
    /// Compile a program and run it, leaving nothing behind
    Run {
        #[command(flatten)]
        link: aot::LinkOptions,
        /// Source file
        file: PathBuf,
        /// Arguments for the program, which `std::env::args` gives it
        #[arg(trailing_var_arg = true, allow_hyphen_values = true)]
        args: Vec<String>,
    },
    /// Run on the bytecode interpreter and report a runtime profile
    Profile {
        /// Write a standalone HTML report instead of printing the profile to stderr
        #[arg(long, value_name = "PATH")]
        html: Option<PathBuf>,
        /// Source file
        file: PathBuf,
        /// Arguments for the program, which `std::env::args` gives it
        #[arg(trailing_var_arg = true, allow_hyphen_values = true)]
        args: Vec<String>,
    },
    /// Type-check a program without running it
    Check {
        /// Source file
        file: PathBuf,
    },
    /// Run a program's tests: the `test` blocks in it and in the modules
    /// it imports
    Test {
        /// Source file
        file: PathBuf,
        /// Run only the tests whose names contain this
        filter: Option<String>,
        /// How many seeds to try on a test that starts tasks, each giving
        /// two schedules: an order in which its tasks run, and when time
        /// passes. 0 runs each test once, with tasks taking turns.
        #[arg(long, default_value_t = 50)]
        seeds: u64,
        /// Run each test in the schedules of this seed only, as a failure
        /// under it says to, to see the failure again
        #[arg(long, conflicts_with = "seeds")]
        seed: Option<u64>,
    },
    /// Start an interactive session on the bytecode interpreter
    Repl,
    /// Start the language server, which an editor runs to talk to over
    /// standard input and output
    Lsp,
}

/// The directory `file` is in, which its imports are found from, and its
/// name there.
fn root_and_name(file: &Path) -> (module::Dir, String) {
    let root = file
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .map_or_else(|| PathBuf::from(""), PathBuf::from);
    let name = file
        .file_name()
        .map_or_else(String::new, |n| n.to_string_lossy().into_owned());
    (module::Dir(root), name)
}

/// Load the program in `file` and the modules it imports, from the
/// directory it is in, and compile it to bytecode.
fn load(file: &Path) -> (diagnostic::Files, Result<vm::Compiled, Vec<Diagnostic>>) {
    let (root, name) = root_and_name(file);
    module::build(&root, &name)
}

/// `aja check`: report the errors the type checker finds in `file` and the
/// modules it imports, and nothing else.
fn check_only(file: &Path) -> ExitCode {
    let (root, name) = root_and_name(file);
    match module::check(&root, &name) {
        (_, Ok(_)) => ExitCode::SUCCESS,
        (files, Err(errors)) => {
            report_all(&errors, &files);
            ExitCode::FAILURE
        }
    }
}

/// `aja run`: compile `file` to a native executable, run it with `args`,
/// and exit as it did. The executable is in the system's temporary
/// directory, and is removed once the program has ended.
fn run(file: &Path, args: &[String], link: &aot::LinkOptions) -> ExitCode {
    let (files, program) = load(file);
    let program = match program {
        Ok(program) => program,
        Err(errors) => {
            report_all(&errors, &files);
            return ExitCode::FAILURE;
        }
    };
    let stem = file.file_stem().unwrap_or(file.as_os_str());
    let exe = std::env::temp_dir().join(format!(
        "aja-run-{}-{}{}",
        std::process::id(),
        stem.to_string_lossy(),
        std::env::consts::EXE_SUFFIX
    ));
    if let Err(message) = aot::build_with(&program, &files, &exe, link) {
        report(&Diagnostic::new(message), "", "");
        return ExitCode::FAILURE;
    }
    let mut child = match std::process::Command::new(&exe).args(args).spawn() {
        Ok(child) => child,
        Err(error) => {
            let _ = std::fs::remove_file(&exe);
            report(
                &Diagnostic::new(format!("could not run the program: {error}")),
                "",
                "",
            );
            return ExitCode::FAILURE;
        }
    };
    // Ctrl-C is for the program, which gets it too: wait for it to finish
    // with it instead of stopping first, so that the executable is still
    // removed. (It can't be removed while the program runs: macOS stops a
    // program whose file has gone.)
    // (On Windows, it can't be removed while the program runs at all.)
    // SAFETY: ignoring a signal is always allowed.
    unsafe { libc::signal(libc::SIGINT, libc::SIG_IGN) };
    let status = child.wait();
    let _ = std::fs::remove_file(&exe);
    match status {
        Ok(status) => {
            #[cfg(unix)]
            let code = {
                use std::os::unix::process::ExitStatusExt;
                // As a shell reports a program a signal stopped.
                status
                    .code()
                    .or(status.signal().map(|signal| 128 + signal))
                    .unwrap_or(1)
            };
            #[cfg(not(unix))]
            let code = status.code().unwrap_or(1);
            ExitCode::from(code as u8)
        }
        Err(error) => {
            report(
                &Diagnostic::new(format!("could not wait for the program: {error}")),
                "",
                "",
            );
            ExitCode::FAILURE
        }
    }
}

/// `aja test`: run the tests in `file` and the modules it imports, or
/// those whose names contain `filter`, each on a VM of its own, one after
/// another. Each is reported as it finishes, a failure with its error, and
/// then how many passed and failed. Fails if any test did, or if there
/// were none to run, so a filter that matches nothing isn't taken for a
/// pass.
/// Which schedules `aja test` runs a test that starts tasks in, besides
/// the one where tasks take turns.
#[derive(Clone, Copy)]
enum Explore {
    /// Those of up to this many seeds, chosen at random.
    Seeds(u64),
    /// Only those of this seed, and not the one where tasks take turns.
    Replay(u64),
}

/// How long `aja test` explores one test's schedules, at most, before it
/// moves on to the next test.
const EXPLORE_TIME: std::time::Duration = std::time::Duration::from_secs(5);

/// Run test `t` in the two schedules seed `seed` gives (see
/// `Scheduler::explore`): one where its tasks have random priorities, and
/// the same with the running task's priority dropped at one or two
/// random steps. With `capture`, what the test prints is kept and given
/// back with the error if it fails, rather than printed.
fn run_seed(
    program: &vm::Compiled,
    t: &vm::Test,
    seed: u64,
    capture: bool,
) -> Result<(), Box<(vm::RuntimeError, String)>> {
    let run = |schedule: vm::Schedule| {
        if capture {
            vm::native::CAPTURED.with(|c| *c.borrow_mut() = Some(String::new()));
        }
        let mut vm = Vm::new();
        vm.explore(schedule);
        let result = vm.run_test(program, t);
        let output = vm::native::CAPTURED
            .with(|c| c.borrow_mut().take())
            .unwrap_or_default();
        result
            .map(|()| vm.last_run().1)
            .map_err(|e| Box::new((e, output)))
    };
    let steps = run(vm::Schedule {
        seed,
        changes: 0,
        steps: 0,
    })?;
    run(vm::Schedule {
        seed,
        changes: 1 + (seed % 2) as u32,
        steps,
    })
    .map(|_| ())
}

/// A seed to start from, different on each run of `aja test`.
fn random_seed() -> u64 {
    use std::hash::{BuildHasher, RandomState};
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| d.as_nanos() as u64);
    RandomState::new().hash_one(now) >> 16
}

fn test(file: &Path, filter: Option<&str>, explore: Explore) -> ExitCode {
    let (root, name) = root_and_name(file);
    let (files, program) = module::build_tests(&root, &name);
    let program = match program {
        Ok(program) => program,
        Err(errors) => {
            report_all(&errors, &files);
            return ExitCode::FAILURE;
        }
    };
    let tests: Vec<&vm::Test> = program
        .tests
        .iter()
        .filter(|t| filter.is_none_or(|f| t.name.contains(f)))
        .collect();
    if tests.is_empty() {
        let what = match filter {
            Some(f) => format!("no tests in {} have {f:?} in their names", file.display()),
            None => format!(
                "no tests found in {} or the modules it imports",
                file.display()
            ),
        };
        let help = match filter {
            Some(_) => "run `aja test` without a filter to see every test's name",
            None => "add a test at the top level of a file: `test \"adds two numbers\" { ... }`",
        };
        report(&Diagnostic::new(what).with_help(Some(help.into())), "", "");
        return ExitCode::FAILURE;
    }

    let color = diagnostic::use_color();
    let paint = |code: &str, text: &str| {
        if color {
            format!("\x1b[{code}m{text}\x1b[0m")
        } else {
            text.to_string()
        }
    };
    let started = std::time::Instant::now();
    let mut failed = Vec::new();
    let mut next_seed = random_seed();
    for (i, t) in tests.iter().enumerate() {
        let label = match t.module.as_str() {
            "" => format!("{:?}", t.name),
            module => format!("{module}: {:?}", t.name),
        };
        // The schedules run, and the seed of the one that failed, with
        // what the test printed in it.
        let mut schedules = 1;
        let mut failed_in = None;
        let result = match explore {
            Explore::Replay(seed) => {
                failed_in = Some((seed, String::new()));
                run_seed(&program, t, seed, false).map_err(|failed| failed.0)
            }
            Explore::Seeds(seeds) => {
                let mut vm = Vm::new();
                let mut result = vm.run_test(&program, t);
                let (spawned, _, used_net) = vm.last_run();
                // A test that starts no tasks has one schedule, and one
                // that uses the network depends on it as much as on any
                // seed.
                if result.is_ok() && spawned > 0 && !used_net {
                    let exploring = std::time::Instant::now();
                    for _ in 0..seeds {
                        if exploring.elapsed() > EXPLORE_TIME {
                            break;
                        }
                        let seed = next_seed;
                        next_seed = next_seed.wrapping_add(1);
                        schedules += 2;
                        if let Err(failed) = run_seed(&program, t, seed, true) {
                            let (e, output) = *failed;
                            result = Err(e);
                            failed_in = Some((seed, output));
                            break;
                        }
                    }
                }
                result
            }
        };
        // Each line is written once the test has finished, after anything
        // it printed itself.
        let mut out = io::stdout();
        let written = match result {
            Ok(()) if schedules > 1 => writeln!(
                out,
                "{} {label} ({schedules} schedules)",
                paint("32", "pass")
            ),
            Ok(()) => writeln!(out, "{} {label}", paint("32", "pass")),
            // Whoever was reading has all they wanted.
            Err(err) if err.message == vm::OUTPUT_CLOSED => return ExitCode::from(141),
            Err(err) => {
                let mut d = err.to_diagnostic_in(&files);
                d.notes.push(format!("in test {label}"));
                match &failed_in {
                    Some((seed, _)) if matches!(explore, Explore::Replay(_)) => {
                        d.notes.push(format!("in a schedule of seed {seed}"));
                    }
                    Some((seed, output)) => {
                        // What the test printed in the schedule that
                        // failed, which was kept until now.
                        let _ = out.write_all(output.as_bytes());
                        d.notes.push(format!(
                            "in a schedule of seed {seed}, where tasks ran in another \
                             order than they take turns in; to run it again: \
                             aja test {} {:?} --seed {seed}",
                            file.display(),
                            t.name,
                        ));
                    }
                    None => {}
                }
                let written = writeln!(out, "{} {label}", paint("1;31", "FAIL"));
                let _ = out.flush();
                eprint!("{}", d.render_in(&files, color));
                if i + 1 < tests.len() {
                    eprintln!();
                }
                failed.push(label);
                written
            }
        };
        if written.and_then(|()| out.flush()).is_err() {
            return ExitCode::from(141);
        }
    }

    let passed = tests.len() - failed.len();
    let skipped = program.tests.len() - tests.len();
    let mut summary = format!("{passed} passed, {} failed", failed.len());
    if skipped > 0 {
        summary.push_str(&format!(", {skipped} filtered out"));
    }
    let time = format!("{:.2}s", started.elapsed().as_secs_f64());
    if failed.is_empty() {
        println!("\n{} ({time})", paint("32", &summary));
        ExitCode::SUCCESS
    } else {
        println!("\n{} ({time})", paint("1;31", &summary));
        println!("failed:");
        for label in &failed {
            println!("    {label}");
        }
        ExitCode::FAILURE
    }
}

/// `aja build`: compile `file` to a native executable.
fn build(file: &Path, output: Option<PathBuf>, link: &aot::LinkOptions) -> ExitCode {
    let (files, program) = load(file);
    let program = match program {
        Ok(program) => program,
        Err(errors) => {
            report_all(&errors, &files);
            return ExitCode::FAILURE;
        }
    };
    let output = output.unwrap_or_else(|| {
        let name = file.file_stem().unwrap_or(file.as_os_str());
        // A file with no extension would be its own output.
        if cfg!(windows) {
            PathBuf::from(name).with_extension("exe")
        } else if file.extension().is_some() {
            PathBuf::from(name)
        } else {
            PathBuf::from(name).with_extension("out")
        }
    });
    match aot::build_with(&program, &files, &output, link) {
        Ok(()) => ExitCode::SUCCESS,
        Err(message) => {
            report(&Diagnostic::new(message), "", "");
            ExitCode::FAILURE
        }
    }
}

fn main() -> ExitCode {
    let cli = <Cli as clap::Parser>::parse();
    match cli.command {
        Some(Command::Build { file, output, link }) => return build(&file, output, &link),
        Some(Command::Run { file, args, link }) => return run(&file, &args, &link),
        Some(Command::Profile { file, args, html }) => {
            let output = html.map_or(ProfileOutput::Stderr, ProfileOutput::Html);
            return interpret(&file, args, Some(output));
        }
        Some(Command::Check { file }) => return check_only(&file),
        Some(Command::Test {
            file,
            filter,
            seeds,
            seed,
        }) => {
            let explore = match seed {
                Some(seed) => Explore::Replay(seed),
                None => Explore::Seeds(seeds),
            };
            return test(&file, filter.as_deref(), explore);
        }
        Some(Command::Lsp) => {
            return match aja_lsp::run() {
                Ok(()) => ExitCode::SUCCESS,
                Err(error) => {
                    report(
                        &Diagnostic::new(format!("language server: {error}")),
                        "",
                        "",
                    );
                    ExitCode::FAILURE
                }
            };
        }
        Some(Command::Repl) => {
            run_repl();
            return ExitCode::SUCCESS;
        }
        // With no command: a file runs on the bytecode interpreter, and
        // no file is the REPL.
        None => {}
    }

    let Some(file) = cli.file else {
        // REPL mode
        run_repl();
        return ExitCode::SUCCESS;
    };

    interpret(&file, cli.args, None)
}

enum ProfileOutput {
    Stderr,
    Html(PathBuf),
}

fn interpret(file: &Path, args: Vec<String>, profile: Option<ProfileOutput>) -> ExitCode {
    vm::set_args(args);
    let (files, program) = load(file);
    let program = match program {
        Ok(program) => program,
        Err(errors) => {
            report_all(&errors, &files);
            return ExitCode::FAILURE;
        }
    };

    let mut vm = Vm::new();
    let result = if let Some(output) = profile {
        let (result, report) = vm.profile_program(&program);
        match output {
            ProfileOutput::Stderr => eprint!("{}", report.render(&files)),
            ProfileOutput::Html(path) => {
                if let Err(error) = std::fs::write(&path, report.render_html(&files)) {
                    eprintln!(
                        "error: could not write profile to '{}': {error}",
                        path.display()
                    );
                    if result.is_ok() {
                        return ExitCode::FAILURE;
                    }
                }
            }
        }
        result
    } else {
        vm.run_program(&program)
    };
    match result {
        Ok(_) => ExitCode::SUCCESS,
        // Whoever was reading has all they wanted, so there's nothing to
        // report; the status is that of a program stopped by SIGPIPE.
        Err(err) if err.message == vm::OUTPUT_CLOSED => ExitCode::from(141),
        Err(err) => {
            report_all(&[err.to_diagnostic_in(&files)], &files);
            ExitCode::FAILURE
        }
    }
}

/// Print diagnostics from a program's files to stderr, then a summary line
/// if there is more than one.
fn report_all(diagnostics: &[Diagnostic], files: &diagnostic::Files) {
    for (i, d) in diagnostics.iter().enumerate() {
        if i > 0 {
            eprintln!();
        }
        eprint!("{}", d.render_in(files, diagnostic::use_color()));
    }
    if diagnostics.len() > 1 {
        eprintln!("\n{} errors found", diagnostics.len());
    }
}

/// Print a diagnostic to stderr, with a source snippet when it has a location.
fn report(diagnostic: &Diagnostic, source: &str, path: &str) {
    eprint!(
        "{}",
        diagnostic.render(source, path, diagnostic::use_color())
    );
}

/// Print every type error, then a summary line.
fn report_type_errors(errors: &[check::TypeError], source: &str, path: &str) {
    for (i, e) in errors.iter().enumerate() {
        if i > 0 {
            eprintln!();
        }
        report(&e.to_diagnostic(), source, path);
    }
    if errors.len() > 1 {
        eprintln!("\n{} type errors found", errors.len());
    }
}

fn run_repl() {
    println!("Welcome to the Aja REPL! Type expressions or statements to evaluate them.");
    println!("Type 'exit' or 'quit' to exit, or 'help' for more information.");

    let mut repl = Repl {
        checker: check::Checker::new(),
        compiler: Compiler::new(),
        vm: Vm::new(),
    };

    // Every input becomes the next line of one session, so errors in code from
    // earlier inputs (e.g. a closure defined earlier) still point at the right line.
    let mut history = String::new();
    let mut line_no: u32 = 0;

    loop {
        print!("> ");
        io::stdout().flush().unwrap();

        let mut input = String::new();
        match io::stdin().read_line(&mut input) {
            // End of input (e.g. Ctrl-D)
            Ok(0) => {
                println!();
                break;
            }
            Ok(_) => {
                let input = input.trim();

                // Handle special commands
                match input {
                    "exit" | "quit" => {
                        println!("Goodbye!");
                        break;
                    }
                    "help" => {
                        println!("Available commands:");
                        println!("  exit, quit - Exit the REPL");
                        println!("  help - Show this help message");
                        println!("  Any valid expression or statement - Evaluate it");
                        continue;
                    }
                    "" => continue,
                    _ => {}
                }

                // Parse and evaluate the input (try statement first, then expression)
                line_no += 1;
                history.push_str(input);
                history.push('\n');

                let tokens = match lexer::tokenize_from_line(input, line_no) {
                    Ok(tokens) => tokens,
                    Err(e) => {
                        report(&e.to_diagnostic(), &history, "<repl>");
                        continue;
                    }
                };

                // Try parsing as a statement first, then as an expression.
                let parsed = match Parser::new(tokens.clone().into_iter()).parse_stmt_only() {
                    Ok(stmt) => Ok(stmt),
                    Err(_) => Parser::new(tokens.into_iter())
                        .parse_expr_only()
                        .map(Statement::Expr),
                };
                match parsed {
                    Ok(stmt) => repl.eval(&stmt, &history),
                    Err(e) => report(&e.to_diagnostic(), &history, "<repl>"),
                }
            }
            Err(error) => {
                report(
                    &Diagnostic::new(format!("could not read input: {error}")),
                    "",
                    "<repl>",
                );
                break;
            }
        }
    }
}

/// The REPL's state, which carries over from one input to the next.
struct Repl {
    checker: check::Checker,
    compiler: Compiler,
    vm: Vm,
}

impl Repl {
    /// Check, compile, and run one input, printing its value or its errors.
    fn eval(&mut self, stmt: &Statement, history: &str) {
        // An input that fails at runtime must not leave behind the variables
        // it would have defined, so keep what to go back to.
        let saved = (self.checker.clone(), self.compiler.clone());

        let types = match self.checker.check_repl_stmt(stmt) {
            Ok(types) => types,
            Err(errors) => return report_type_errors(&errors, history, "<repl>"),
        };
        let input = match self.compiler.repl(stmt, &types, input_span(history)) {
            Ok(input) => input,
            Err(err) => {
                report(&err, history, "<repl>");
                (self.checker, self.compiler) = saved;
                return;
            }
        };
        match self.vm.run_repl(&input) {
            Ok(Value::Void) => {}
            Ok(value) => println!("{}", self.vm.heap.repr(&value)),
            Err(err) => {
                report(&err.to_diagnostic(), history, "<repl>");
                (self.checker, self.compiler) = saved;
            }
        }
    }
}

/// The span of the most recent REPL input: the last line of `history`.
fn input_span(history: &str) -> ast::Span {
    let line = history.lines().count() as u32;
    let len = history
        .lines()
        .last()
        .map_or(0, |l| l.chars().count() as u32);
    ast::Span::new(
        ast::Location::new(0, line, 1),
        ast::Location::new(len, line, len + 1),
    )
}
