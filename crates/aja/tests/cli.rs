//! The `aja` tool's commands: `run`, `profile`, `check`, `test`, and `repl`.
//! (`build` is in `aot.rs`.)

use std::{
    io::Write,
    path::PathBuf,
    process::{Command, Output, Stdio},
};

/// A directory for a test's files, removed when the test ends.
struct Dir(PathBuf);

impl Dir {
    fn new(name: &str) -> Dir {
        let dir = std::env::temp_dir().join(format!("aja-cli-{name}-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        Dir(dir)
    }

    /// Write a program to `main.aja` in the directory.
    fn program(&self, source: &str) -> PathBuf {
        let file = self.0.join("main.aja");
        std::fs::write(&file, source).unwrap();
        file
    }

    /// The names of the files in the directory.
    fn files(&self) -> Vec<String> {
        let mut names: Vec<String> = std::fs::read_dir(&self.0)
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        names.sort();
        names
    }
}

impl Drop for Dir {
    fn drop(&mut self) {
        std::fs::remove_dir_all(&self.0).ok();
    }
}

fn aja() -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_aja"));
    command.env("NO_COLOR", "1");
    command
}

/// Run `command` with `input` as its standard input, and give what it
/// printed and how it ended.
fn run(command: &mut Command, input: &str) -> (String, String, Option<i32>) {
    let mut child = command
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("aja starts");
    let _ = child.stdin.take().unwrap().write_all(input.as_bytes());
    let Output {
        stdout,
        stderr,
        status,
    } = child.wait_with_output().unwrap();
    (
        String::from_utf8_lossy(&stdout).into_owned(),
        String::from_utf8_lossy(&stderr).into_owned(),
        status.code(),
    )
}

#[test]
fn profile_counts_tail_calls_across_tasks_and_preserves_program_output() {
    let dir = Dir::new("profile");
    let file = dir.program(
        "import std::env;
import std::task;
fn down(n: int) -> int { if n == 0 { 0 } else { down(n - 1) } }
fn main() {
    println(env::args());
    task::scope(fn(s) {
        let child = s.spawn(fn() { down(3) });
        println(down(2) + child.join());
    });
}",
    );
    let (out, err, status) = run(aja().arg("profile").arg(&file).arg("--flag"), "");
    assert_eq!(status, Some(0), "{err}");
    assert_eq!(out, "[\"--flag\"]\n0\n");
    assert!(err.contains("Tasks spawned: 1"), "{err}");
    let row = err.lines().find(|line| line.contains("  down (")).unwrap();
    assert!(row.contains("main.aja:3:"), "{row}");
    let columns: Vec<_> = row.split_whitespace().collect();
    assert_eq!(columns[2], "7");
    assert!(columns[3].parse::<u64>().unwrap() >= 7);
    assert_eq!(
        run(aja().arg(file).arg("--flag"), ""),
        (out, String::new(), status)
    );
}

#[test]
fn profile_exports_standalone_html_with_escaped_source_locations() {
    let dir = Dir::new("profile-html");
    let file = dir.0.join("a&b.aja");
    std::fs::write(&file, "fn main() { let f = fn() { 42 }; println(f()); }").unwrap();
    let report = dir.0.join("report.html");
    let result = run(aja().args(["profile", "--html"]).arg(&report).arg(file), "");
    assert_eq!(result, ("42\n".into(), String::new(), Some(0)));
    let html = std::fs::read_to_string(report).unwrap();
    assert!(html.contains("a&amp;b.aja</title>"));
    let (_, data) = html.split_once(r#"type="application/json">"#).unwrap();
    let (data, _) = data.split_once("</script>").unwrap();
    assert!(!data.contains('<'));
    let data: serde_json::Value = serde_json::from_str(data).unwrap();
    let rows = data["rows"].as_array().unwrap();
    assert!(rows.iter().any(|r| r["name"] == "<closure>"));
    assert!(rows.iter().any(|r| r["name"] == "main"));
    assert!(rows
        .iter()
        .all(|r| r["location"].as_str().unwrap().contains("a&b.aja:1:")));
    assert!(!html.contains("<script src="));
}

#[test]
fn profile_reports_html_write_failures() {
    let dir = Dir::new("profile-html-error");
    let file = dir.program("fn main() {}");
    let (_, err, status) = run(aja().args(["profile", "--html"]).arg(&dir.0).arg(file), "");
    assert_eq!(status, Some(1));
    assert!(err.contains("could not write profile"), "{err}");
}

#[test]
fn profile_includes_the_failing_function_and_reports_the_error() {
    let dir = Dir::new("profile-error");
    let file = dir.program("fn divide(n: int) -> int { 1 / n } fn main() { println(divide(0)); }");
    let (_, err, status) = run(aja().arg("profile").arg(file), "");
    assert_eq!(status, Some(1));
    assert!(err.contains("error: division by zero"), "{err}");
    assert!(err.contains("  divide ("), "{err}");
}

#[test]
fn run_compiles_and_runs_a_program_and_leaves_nothing() {
    let dir = Dir::new("run");
    dir.program(
        "import std::env;
import std::io;
fn main() -> Result<void, io::Error> {
    println(env::args());
    for line in io::stdin().lines() {
        println(\"> {line?}\");
    }
    Ok(void)
}
",
    );
    // Its temporary files go in a directory of their own, to see what is
    // left of them. Flags after the file are the program's, not `aja`'s.
    let tmp = Dir::new("run-tmp");
    let out = run(
        aja().current_dir(&dir.0).env("TMPDIR", &tmp.0).args([
            "run",
            "main.aja",
            "8080",
            "-v",
            "--output=x",
        ]),
        "one\ntwo\n",
    );
    assert_eq!(
        out,
        (
            "[\"8080\", \"-v\", \"--output=x\"]\n> one\n> two\n".into(),
            String::new(),
            Some(0)
        )
    );
    assert_eq!(dir.files(), ["main.aja"]);
    // Only the runtime library, which is kept for the next build.
    let left = tmp.files();
    assert!(
        left.iter()
            .all(|f| f.starts_with("aja-runtime-") && f.ends_with(".a")),
        "{left:?}"
    );
}

#[test]
fn run_ends_as_the_program_does() {
    let dir = Dir::new("run-fails");
    let file = dir.program("fn main() { let xs = [1]; println(\"before\"); println(xs[2]); }\n");
    let (stdout, stderr, status) = run(aja().arg("run").arg(&file), "");
    assert_eq!(stdout, "before\n");
    assert!(
        stderr.starts_with("error: index 2 is out of range for a list of length 1\n"),
        "{stderr}"
    );
    assert_eq!(status, Some(1));

    // A program that doesn't compile isn't run.
    let file = dir.program("fn main() { println(nope); }\n");
    let (stdout, stderr, status) = run(aja().arg("run").arg(&file), "");
    assert_eq!(stdout, "");
    assert!(
        stderr.starts_with("error: cannot find variable 'nope' in this scope\n"),
        "{stderr}"
    );
    assert_eq!(status, Some(1));
}

#[test]
fn check_reports_type_errors_and_runs_nothing() {
    let dir = Dir::new("check");
    // It would print, and then fail, if it ran.
    let file = dir.program("fn main() { println(\"ran\"); println(1 / (1 - 1)); }\n");
    assert_eq!(
        run(aja().arg("check").arg(&file), ""),
        (String::new(), String::new(), Some(0))
    );
    assert_eq!(dir.files(), ["main.aja"]);

    std::fs::write(
        dir.0.join("shapes.aja"),
        "pub fn area(w: int) -> int { w * \"2\" }\n",
    )
    .unwrap();
    let file = dir.program(
        "import shapes;
fn main() {
    let n: str = shapes::area(2);
    println(n);
}
",
    );
    let (stdout, stderr, status) = run(aja().arg("check").arg(&file), "");
    assert_eq!(stdout, "");
    assert_eq!(status, Some(1));
    // Every module's errors, each in its file.
    assert!(stderr.contains("shapes.aja:1:"), "{stderr}");
    assert!(stderr.contains("main.aja:3:"), "{stderr}");
    assert!(stderr.ends_with("2 errors found\n"), "{stderr}");
}

#[test]
fn repl_evaluates_what_it_is_given() {
    let (stdout, stderr, status) = run(aja().arg("repl"), "let x = 20\nx * 2 + 2\nexit\n");
    assert!(stdout.contains("> 42\n"), "{stdout}");
    assert!(stdout.ends_with("Goodbye!\n"), "{stdout}");
    assert_eq!((stderr.as_str(), status), ("", Some(0)));
}

#[test]
fn test_runs_each_test_and_reports_failures() {
    let dir = Dir::new("test");
    std::fs::write(
        dir.0.join("half.aja"),
        "pub fn half(n: int) -> int { n / 2 }
test \"halves\" { assert(half(4) == 2); }",
    )
    .unwrap();
    let file = dir.program(
        "import half::{half};
import std::testing::{assert_eq};
test \"prints\" { println(\"hi\"); }
test \"is wrong\" { assert_eq(half(5), 3); }
test \"divides by zero\" { println(10 / (half(1))); }",
    );
    let (out, err, code) = run(aja().arg("test").arg(&file), "");
    // Each test's line comes after what it printed. (The summary says how
    // long the tests took, so it's checked apart.)
    let lines: Vec<&str> = out.lines().filter(|l| !l.contains(" passed, ")).collect();
    assert_eq!(
        lines,
        [
            "hi",
            "pass \"prints\"",
            "FAIL \"is wrong\"",
            "FAIL \"divides by zero\"",
            "pass half: \"halves\"",
            "",
            "failed:",
            "    \"is wrong\"",
            "    \"divides by zero\"",
        ]
    );
    assert!(out.contains("\n2 passed, 2 failed ("), "{out}");
    assert!(
        err.contains(
            "error: assertion failed: the values are not equal
  expected: 3
     found: 2
 --> "
        ),
        "{err}"
    );
    assert!(
        err.contains("4 | test \"is wrong\" { assert_eq(half(5), 3); }"),
        "{err}"
    );
    assert!(err.contains("= note: in test \"is wrong\""), "{err}");
    assert!(err.contains("error: division by zero"), "{err}");
    assert_eq!(code, Some(1));

    // A filter runs only the tests whose names contain it.
    let (out, err, code) = run(aja().arg("test").arg(&file).arg("halve"), "");
    assert!(
        out.starts_with("pass half: \"halves\"\n\n1 passed, 0 failed, 3 filtered out ("),
        "{out}"
    );
    assert_eq!((err.as_str(), code), ("", Some(0)));
}

#[test]
fn test_fails_when_there_are_no_tests_to_run() {
    let dir = Dir::new("test-none");
    let file = dir.program("fn main() {}");
    let (_, err, code) = run(aja().arg("test").arg(&file), "");
    assert!(err.starts_with("error: no tests found in "), "{err}");
    assert_eq!(code, Some(1));
    let file = dir.program("test \"a\" {}");
    let (_, err, code) = run(aja().arg("test").arg(&file).arg("b"), "");
    assert!(err.contains("have \"b\" in their names"), "{err}");
    assert_eq!(code, Some(1));
}

#[test]
fn test_reports_errors_in_tests_before_running_any() {
    let dir = Dir::new("test-errors");
    let file = dir.program("test \"a\" { assert(true); }\ntest \"b\" { 1 + \"x\"; }");
    let (out, err, code) = run(aja().arg("test").arg(&file), "");
    assert_eq!(out, "");
    assert!(err.starts_with("error: "), "{err}");
    assert_eq!(code, Some(1));
    // `run` and `check` find them too.
    let (_, _, code) = run(aja().arg("check").arg(&file), "");
    assert_eq!(code, Some(1));
}

#[test]
fn gc_trace_reports_each_collection_and_drop() {
    let dir = Dir::new("gc-trace");
    let file = dir.program(
        "fn main() {
    var i = 0;
    var total = 0;
    while i < 20_000 {
        let s = \"garbage {i}\";
        total = total + s.len();
        i = i + 1;
    }
    println(total);
}",
    );
    let (out, err, code) = run(aja().env("AJA_GC", "trace").arg(&file), "");
    assert_eq!(code, Some(0));
    assert_eq!(out, "248890\n");
    let line = err
        .lines()
        .find(|l| l.starts_with("gc #") && l.contains(" mark "))
        .unwrap_or_else(|| panic!("no collection trace in {err}"));
    for field in [
        " sweep ",
        " ms, live ",
        " bytes in ",
        " slots, ",
        " slots used, ",
        " garbage slots",
    ] {
        assert!(line.contains(field), "{line}");
    }
    assert!(
        err.lines().any(|l| l.starts_with("gc #")
            && l.contains(" drop ")
            && l.contains(" garbage objects")),
        "{err}"
    );
}

#[test]
fn the_testing_example_passes() {
    let (out, err, code) = run(aja().arg("test").arg("../../examples/testing.aja"), "");
    assert_eq!((err.as_str(), code), ("", Some(0)), "{out}");
    assert!(out.contains("\n4 passed, 0 failed ("), "{out}");
}

#[test]
fn test_runs_tests_that_start_tasks_in_other_schedules() {
    let dir = Dir::new("test-schedules");
    let file = dir.program(
        "import std::task;
import std::channel;
import std::testing::{assert_eq};
test \"assumes an order\" {
    let (tx, rx) = channel::new(2);
    task::scope(fn(s) {
        s.spawn(fn() { tx.send(1); });
        s.spawn(fn() { tx.send(2); });
    });
    println(\"sent\");
    assert_eq(rx.recv(), Some(1));
}
test \"sleeps\" {
    let total = task::scope(fn(s) {
        let a = s.spawn(fn() { sleep(50); 1 });
        let b = s.spawn(fn() { 2 });
        a.join() + b.join()
    });
    assert_eq(total, 3);
}
test \"starts no tasks\" { assert_eq(1 + 1, 2); }",
    );
    // With tasks taking turns, the first task sends first.
    let (out, err, code) = run(aja().arg("test").arg(&file).arg("--seeds").arg("0"), "");
    assert!(out.contains("\n3 passed, 0 failed ("), "{out}{err}");
    assert_eq!(code, Some(0));

    // In other schedules the second may; the one that shows it is named
    // by its seed, and what the test printed in it comes before.
    let started = std::time::Instant::now();
    let (out, err, code) = run(aja().arg("test").arg(&file), "");
    assert!(
        out.starts_with("sent\nsent\nFAIL \"assumes an order\"\n"),
        "{out}"
    );
    // Time passes as the scheduler says, so a sleep in 100 schedules
    // takes no longer than in one.
    assert!(started.elapsed() < std::time::Duration::from_secs(4));
    assert!(out.contains("pass \"sleeps\" (101 schedules)\n"), "{out}");
    assert!(out.contains("pass \"starts no tasks\"\n"), "{out}");
    assert!(err.contains("found: Some(2)"), "{err}");
    assert_eq!(code, Some(1));
    let seed = err
        .split("--seed ")
        .nth(1)
        .and_then(|rest| rest.split_whitespace().next())
        .unwrap_or_else(|| panic!("no seed in {err}"));

    // The seed runs the test in the same schedules, and so fails the same
    // way, every time.
    for _ in 0..3 {
        let (out, replayed, code) = run(
            aja()
                .arg("test")
                .arg(&file)
                .arg("assumes an order")
                .arg("--seed")
                .arg(seed),
            "",
        );
        assert!(out.contains("FAIL \"assumes an order\""), "{out}");
        assert!(replayed.contains("found: Some(2)"), "{replayed}");
        assert!(
            replayed.contains(&format!("= note: in a schedule of seed {seed}\n")),
            "{replayed}"
        );
        assert_eq!(code, Some(1));
    }
}
