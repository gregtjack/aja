//! Programs compiled ahead of time, with `aja build`, do what they do when
//! `aja` runs them on the VM.

use std::{
    io::Write,
    path::{Path, PathBuf},
    process::{Command, Output, Stdio},
};

/// A directory for a test's files, removed when the test ends.
struct Dir(PathBuf);

impl Dir {
    fn new(name: &str) -> Dir {
        let dir = std::env::temp_dir().join(format!("aja-aot-{name}-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        Dir(dir)
    }

    /// Write a program to `main.aja` in the directory.
    fn program(&self, source: &str) -> PathBuf {
        let file = self.0.join("main.aja");
        std::fs::write(&file, source).unwrap();
        file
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

#[test]
#[ignore = "requires Raylib and a graphical session"]
fn raylib_resources() {
    let dir = Dir::new("raylib");
    let file = dir.program(r##"
import std::raylib;
import std::raylib::{Vertex, vec2, vec3};

fn main() {
    raylib::SetConfigFlags(raylib::FLAG_WINDOW_HIDDEN);
    raylib::InitWindow(128, 128, "Resource test");
    defer raylib::CloseWindow();
    let v = Vertex { position: vec3(0.0, 0.0, 0.0), normal: vec3(0.0, 0.0, 1.0),
        uv: vec2(0.0, 0.0), color: raylib::WHITE };
    assert(!raylib::IsMeshValid(raylib::MeshFromTriangles([v, v])));
    let mesh = raylib::MeshFromTriangles([v, Vertex { position: vec3(2.0, 0.0, 0.0), ..v },
        Vertex { position: vec3(0.0, 1.0, 0.0), ..v }]);
    assert(raylib::GetMeshBoundingBox(mesh).max.x == 2.0);
    let corners = Array::from([vec3(0.0, 0.0, 0.0), vec3(0.0, 0.0, 3.0), vec3(0.0, 1.0, 0.0)]);
    let bare = raylib::MeshFromArrays(corners, Array::from([]), Array::from([]), Array::from([]));
    assert(raylib::GetMeshBoundingBox(bare).max.z == 3.0);
    raylib::UnloadMesh(bare);
    assert(!raylib::IsMeshValid(raylib::MeshFromArrays(corners, Array::from([]), Array::from([]),
        Array::from([raylib::RED]))));
    let model = raylib::LoadModelFromMesh(mesh);
    assert(!raylib::IsMeshValid(mesh));
    raylib::UnloadMesh(mesh);
    assert(raylib::IsModelValid(model) && raylib::GetModelBoundingBox(model).max.y == 1.0);
    let alias = model;
    raylib::UnloadModel(model);
    let cube = raylib::LoadModelFromMesh(raylib::GenMeshCube(1.0, 1.0, 1.0));
    raylib::UnloadModel(alias);
    assert(!raylib::IsModelValid(alias) && raylib::IsModelValid(cube));
    defer raylib::UnloadModel(cube);

    let path = "examples/raylib/butterfly.gltf";
    let butterfly = raylib::LoadModel(path);
    defer raylib::UnloadModel(butterfly);
    let clips = raylib::LoadModelAnimations(path);
    assert(raylib::GetAnimationCount(clips) == 1);
    let frames = raylib::GetAnimationFrameCount(clips, 0);
    assert(frames > 1 && raylib::GetAnimationFrameCount(clips, -1) == 0);
    assert(!raylib::IsModelAnimationValid(cube, clips, 0));
    assert(!raylib::UpdateModelAnimation(butterfly, clips, 1, 0));
    assert(!raylib::UpdateModelAnimation(butterfly, clips, 0, frames));
    assert(raylib::UpdateModelAnimation(butterfly, clips, 0, frames / 2));
    raylib::UnloadModelAnimations(clips);
    assert(!raylib::UpdateModelAnimation(butterfly, clips, 0, 0));

    let shader = raylib::LoadShaderFromMemory("", "#version 330\nuniform float k; out vec4 c; void main() \{ c = vec4(k); }");
    let loc = raylib::GetShaderLocation(shader, "k");
    assert(loc >= 0 && raylib::SetModelShader(cube, shader));
    raylib::SetShaderFloat(shader, loc, 0.5);
    raylib::UnloadShader(shader);
    assert(!raylib::IsShaderValid(shader));
    raylib::BeginDrawing();
    raylib::BeginMode3D(raylib::camera3d(vec3(0.0, 0.0, 3.0), v.position, 45.0));
    raylib::DrawModel(cube, v.position, 1.0, raylib::WHITE);
    raylib::EndMode3D();
    raylib::EndDrawing();
}
"##);
    let out = aja()
        .current_dir(Path::new(env!("CARGO_MANIFEST_DIR")).join("../.."))
        .args(["run", "-lraylib"])
        .arg(file)
        .env("AJA_STRESS", "1")
        .output()
        .unwrap();
    assert!(out.status.success(), "{:?}", outcome(&out));
}

#[test]
#[ignore = "requires Raylib and an audio device"]
fn raylib_audio() {
    let dir = Dir::new("audio");
    let file = dir.program(r##"
import std::raylib;

fn main() {
    let samples: Buffer<f32> = Buffer::new();
    for i in 0..22050 { samples.push(if (i / 50) % 2 == 0 { 0.2 } else { -0.2 }); }
    let wave = samples.freeze();
    // Nothing loads without a device.
    assert(!raylib::IsSoundValid(raylib::LoadSoundFromSamples(wave, 44100)));
    raylib::InitAudioDevice();
    assert(raylib::IsAudioDeviceReady());
    assert(!raylib::IsSoundValid(raylib::LoadSoundFromSamples(Array::from([]), 44100)));
    assert(!raylib::IsSoundValid(raylib::LoadSoundFromSamples(wave, 0)));
    assert(!raylib::IsSoundValid(raylib::LoadSound("missing.wav")));
    assert(!raylib::IsMusicValid(raylib::LoadMusicStream("missing.ogg")));
    let sound = raylib::LoadSoundFromSamples(wave, 44100);
    raylib::SetSoundVolume(sound, 0.0);
    raylib::SetSoundPitch(sound, 1.5);
    raylib::SetSoundPan(sound, -1.0);
    raylib::PlaySound(sound);
    assert(raylib::IsSoundPlaying(sound));
    raylib::PauseSound(sound);
    assert(!raylib::IsSoundPlaying(sound));
    raylib::ResumeSound(sound);
    assert(raylib::IsSoundPlaying(sound));
    raylib::StopSound(sound);
    assert(!raylib::IsSoundPlaying(sound));
    let copy = sound;
    raylib::UnloadSound(sound);
    assert(!raylib::IsSoundValid(copy));
    raylib::PlaySound(copy);
    let kept = raylib::LoadSoundFromSamples(wave, 22050);
    raylib::SetMasterVolume(0.5);
    assert(raylib::GetMasterVolume() == 0.5);
    // Closing the device unloads what is still loaded.
    raylib::CloseAudioDevice();
    assert(!raylib::IsAudioDeviceReady() && !raylib::IsSoundValid(kept));
    raylib::PlaySound(kept);
}
"##);
    let out = aja().args(["run", "-lraylib"]).arg(file).output().unwrap();
    assert!(out.status.success(), "{:?}", outcome(&out));
}

#[test]
fn c_bindings_use_the_header_abi_and_work_through_modules() {
    let dir = Dir::new("foreign");
    std::fs::write(
        dir.0.join("sample.h"),
        r#"
#include <string.h>
typedef struct { unsigned char r, g, b, a; } Color;
static Color saved;
static void save(Color c) { saved = c; }
static _Bool same_bytes(const char *a, const char *b) { return a == b; }
static _Bool matches(const char *s, int x, float y, _Bool z) {
    return strcmp(s, "café") == 0 && x == -7 && y == 1.5f && z &&
        saved.r == 255 && saved.g == 2 && saved.b == 3 && saved.a == 128;
}
static uint64_t high(void) { return UINT64_MAX; }
static int32_t low(uint64_t x) { return x == UINT64_MAX ? -42 : 0; }
static _Bool wide(const char *first, Color a, Color b, const char *middle,
                  Color c, Color d, const char *last) {
    return strcmp(first, "one") == 0 && strcmp(middle, "two") == 0 &&
        strcmp(last, "three") == 0 && a.r == 255 && b.g == 2 && c.b == 3 && d.a == 128;
}
"#,
    )
    .unwrap();
    std::fs::write(
        dir.0.join("sample.aja"),
        r#"
struct Color { a: u8, r: u8, g: u8, b: u8 }
extern "sample.h" fn save(c: Color);
extern "sample.h" fn same_bytes(a: str, b: str) -> bool;
pub extern "sample.h" fn matches(s: str, x: i32, y: float, z: bool) -> bool;
pub extern "sample.h" fn high() -> u64;
pub extern "sample.h" fn low(x: u64) -> i32;
extern "sample.h" fn wide(first: str, a: Color, b: Color, middle: str, c: Color, d: Color, last: str) -> bool;
pub fn init() {
    let color = Color { r: 255, g: 2, b: 3, a: 128 };
    save(color);
    let label = "café";
    assert(same_bytes(label, label));
    let compare = same_bytes;
    let dynamic = label + "!";
    assert(compare(dynamic, dynamic));
    // Exercise stack-passed ABI arguments, then the word-array fallback.
    assert(wide("one", color, color, "two", color, color, "three"));
    let indirect = wide;
    assert(indirect("one", color, color, "two", color, color, "three"));
}
"#,
    )
    .unwrap();
    let file = dir.program(
        r#"
import sample;
extern "math.h" fn sqrt(x: float) -> float;
fn main() {
    sample::init();
    let f = sample::matches;
    println(f("café", -7, 1.5, true));
    println(sample::low(sample::high()));
    println(sqrt(2.25));
}
"#,
    );
    let out = aja()
        .args(["run", "-lm", "-I"])
        .arg(&dir.0)
        .arg(&file)
        .output()
        .unwrap();
    assert_eq!(
        outcome(&out),
        ("true\n-42\n1.5\n".into(), String::new(), Some(0))
    );
    let out = aja().arg(file).output().unwrap();
    assert!(!out.status.success());
    assert!(String::from_utf8_lossy(&out.stderr).contains("requires `aja run`"));
}

/// A program with C bindings, `thread.h`'s `thread_id`, built in `dir`.
fn build_with_thread_id(dir: &Dir, source: &str) -> PathBuf {
    std::fs::write(
        dir.0.join("thread.h"),
        r#"
#include <stdint.h>
#ifdef _WIN32
__declspec(dllimport) unsigned long __stdcall GetCurrentThreadId(void);
static uint64_t thread_id(void) { return GetCurrentThreadId(); }
#else
#include <pthread.h>
static uint64_t thread_id(void) { return (uint64_t)pthread_self(); }
#endif
"#,
    )
    .unwrap();
    let file = dir.program(source);
    let exe = dir.0.join("main-bin");
    let out = aja()
        .args(["build", "-I"])
        .arg(&dir.0)
        .arg(&file)
        .arg("-o")
        .arg(&exe)
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    exe
}

#[test]
fn with_c_bindings_main_stays_on_its_thread_while_tasks_use_the_others() {
    let dir = Dir::new("pinned-main");
    let exe = build_with_thread_id(
        &dir,
        r#"
import std::task;
extern "thread.h" fn thread_id() -> u64;

fn fib(n: int) -> int { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }

fn main() {
    let home = thread_id();
    var stayed = true;
    let elsewhere = task::scope(fn(s) {
        let tasks = [20, 21, 22, 23, 20, 21, 22, 23].map(fn(n) {
            s.spawn(fn() { let f = fib(n); (thread_id(), f) })
        });
        // A frame loop: polls, sleeps, and switches, and must come back to
        // its own thread every time.
        while !tasks.all(fn(t) { t.done() }) {
            if thread_id() != home { stayed = false; }
            sleep(1);
        }
        tasks.filter(fn(t) { t.join().0 != home }).len()
    });
    println("main stayed: {stayed}");
    println("tasks ran on other threads: {elsewhere > 0}");
}
"#,
    );
    for stress in [false, true] {
        let out = run(&mut workers(&exe, 4, stress), "");
        assert_eq!(
            outcome(&out),
            (
                "main stayed: true\ntasks ran on other threads: true\n".into(),
                String::new(),
                Some(0)
            ),
            "stress: {stress}"
        );
    }
    // On one worker, everything runs on the main thread.
    let out = run(&mut workers(&exe, 1, false), "");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "main stayed: true\ntasks ran on other threads: false\n"
    );
}

#[test]
fn with_c_bindings_a_task_failing_elsewhere_ends_the_program_from_main() {
    let dir = Dir::new("pinned-fail");
    let exe = build_with_thread_id(
        &dir,
        r#"
import std::task;
extern "thread.h" fn thread_id() -> u64;

fn main() {
    let home = thread_id();
    task::scope(fn(s) {
        // Fails on another thread, while main waits, so main's thread
        // must notice the program has ended, and report it.
        s.spawn(fn() {
            var spins = 0;
            while thread_id() == home { spins = spins + 1; sleep(1); }
            assert(false);
        });
        sleep(60_000);
    });
}
"#,
    );
    for _ in 0..5 {
        let out = run(&mut workers(&exe, 4, false), "");
        let (stdout, stderr, code) = outcome(&out);
        assert_eq!((stdout.as_str(), code), ("", Some(1)), "{stderr}");
        assert!(stderr.contains("assertion failed"), "{stderr}");
        assert!(stderr.contains("in a task spawned at"), "{stderr}");
    }
}

#[test]
fn c_calls_agree_across_direct_tail_indirect_and_large_signatures() {
    let dir = Dir::new("foreign-signatures");
    std::fs::write(
        dir.0.join("types.h"),
        r#"
typedef struct { double x; int32_t y; _Bool valid; uint64_t z; } Row;
typedef struct { Row a, b, c; } Block;
typedef struct { Block a, b, c; } Table;
static Row row(double x, int32_t y, _Bool ok, uint64_t z) { return (Row){x,y,ok,z}; }
static Table table(Row r) { return (Table){ .c.b = r }; }
static Row lookup(Table t) { return t.c.b; }
static double sum(Row r) { return r.valid ? r.x + r.y : 0; }
static double twice(Row r) { return 2*sum(r); }
typedef struct { int64_t x; uint64_t y; _Bool ok; } Key;
typedef struct { Key a, b; } Pair;
static Key choose_key(Pair p, Key fallback) { return p.a.ok ? p.b : fallback; }
"#,
    )
    .unwrap();
    let file = dir.program(
        r#"
struct Row { x: float, y: i32, valid: bool, z: u64 }
struct Block { a: Row, b: Row, c: Row }
struct Table { a: Block, b: Block, c: Block }
struct Key { x: int, y: u64, ok: bool }
struct Pair { a: Key, b: Key }
extern "types.h" fn choose_key(p: Pair, fallback: Key) -> Key;
extern "types.h" fn row(x: float, y: i32, ok: bool, z: u64) -> Row;
extern "types.h" fn table(r: Row) -> Table;
extern "types.h" fn lookup(t: Table) -> Row;
extern "types.h" fn sum(r: Row) -> float;
extern "types.h" fn twice(r: Row) -> float;
fn tail() -> Row { row(5.25, -3, true, 18446744073709551615) }
fn apply(f: (Row) -> float, r: Row) -> float { f(r) }
fn main() {
    let r = tail();
    let other = lookup(table(r));
    assert(other.valid && other.z == 18446744073709551615);
    assert(sum(other) == 2.25 && apply(sum, r) == sum(r));
    assert(apply(twice, other) == 4.5);
    let direct = row(1.0, 1, false, 0);
    assert(sum(direct) == 0.0);
    let a = Key { x: -7, y: 18446744073709551615, ok: true };
    let b = Key { x: 42, y: 0, ok: false };
    let pair = Pair { a, b };
    assert(choose_key(pair, a) == b);
    let indirect = choose_key;
    assert(indirect(Pair { a: b, b }, a) == a);
}
"#,
    );
    let out = aja()
        .arg("run")
        .arg("-I")
        .arg(&dir.0)
        .arg(file)
        .env("AJA_STRESS", "1")
        .output()
        .unwrap();
    assert!(out.status.success(), "{:?}", outcome(&out));
}

#[test]
fn c_struct_results_round_trip_by_name_even_under_gc() {
    let dir = Dir::new("foreign-results");
    std::fs::write(
        dir.0.join("sample.h"),
        r#"
typedef struct { double x; _Bool active; uint64_t id; int8_t y; } Point;
typedef struct { Point first, last; uint32_t serial; } Pair;
typedef struct { Pair a, b; } Group;
static int calls;
static Group make(void) {
    ++calls;
    Point p = {1.25, 1, UINT64_MAX, -42}, q = {0.5, 0, 123, 7};
    return (Group){ {p, q, calls}, {q, p, UINT32_MAX} };
}
static Point select_point(Group g) {
    return g.a.serial == 1 && g.b.serial == UINT32_MAX && g.a.last.id == 123
        && !g.b.first.active && g.b.last.id == UINT64_MAX ? g.a.first : g.a.last;
}
"#,
    )
    .unwrap();
    std::fs::write(
        dir.0.join("sample.aja"),
        r#"
pub struct Point { pub id: u64, pub y: i8, pub active: bool, pub x: float }
pub struct Pair { pub serial: u32, pub last: Point, pub first: Point }
pub struct Group { pub b: Pair, pub a: Pair }
pub extern "sample.h" fn make() -> Group;
pub extern "sample.h" fn select_point(g: Group) -> Point;
"#,
    )
    .unwrap();
    let file = dir.program(
        r#"
import sample;
fn main() {
    let f = sample::make;
    let group = f();
    let p = sample::select_point(group);
    assert(p.active && p.y == -42 && p.x == 1.25);
    assert(p.id == 18446744073709551615);
    assert(group.b.first.x == 0.5);
    println(sample::make().a.serial);
}
"#,
    );
    let out = aja()
        .arg("run")
        .arg("-I")
        .arg(&dir.0)
        .arg(file)
        .env("AJA_STRESS", "1")
        .output()
        .unwrap();
    assert_eq!(outcome(&out), ("2\n".into(), String::new(), Some(0)));
}

#[test]
fn c_bindings_reject_invalid_signatures_and_nul_strings() {
    let dir = Dir::new("foreign-errors");
    for declaration in [
        "fn bad(x);",
        "fn bad(x: List<int>);",
        "fn bad() -> str;",
        "fn bad<T>(x: T);",
        "fn bad() -> Outer; struct Outer { inner: Inner } struct Inner { text: str }",
        "fn bad(x: A); struct A { b: B } struct B { a: A }",
        "fn bad() -> Box<int>; struct Box<T> { item: T }",
    ] {
        let file = dir.program(&format!(
            "extern \"sample.h\" {declaration}\nfn main() {{}}"
        ));
        let out = aja().arg("check").arg(file).output().unwrap();
        assert!(!out.status.success(), "{declaration}");
        assert!(String::from_utf8_lossy(&out.stderr).contains("extern"));
    }
    let file = dir.program(
        "extern \"string.h\" fn strlen(s: str) -> u64;\nfn main() { println(strlen(\"a\0b\")); }",
    );
    let out = Command::new(build(&file, &dir)).output().unwrap();
    assert!(!out.status.success());
    assert!(String::from_utf8_lossy(&out.stderr).contains("NUL byte"));
}

/// Compile `file` to an executable in `dir`.
fn build(file: &Path, dir: &Dir) -> PathBuf {
    let exe = dir.0.join(file.file_stem().unwrap());
    let out = aja()
        .arg("build")
        .arg(file)
        .arg("-o")
        .arg(&exe)
        .output()
        .expect("aja runs");
    assert!(
        out.status.success(),
        "building {} failed: {}",
        file.display(),
        String::from_utf8_lossy(&out.stderr)
    );
    exe
}

/// Run `command` with `input` as its standard input.
fn run(command: &mut Command, input: &str) -> Output {
    let mut child = command
        .env("NO_COLOR", "1")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("the program starts");
    // A program that doesn't read its input may have exited already.
    let _ = child.stdin.take().unwrap().write_all(input.as_bytes());
    child.wait_with_output().unwrap()
}

/// What a run printed and how it ended.
fn outcome(out: &Output) -> (String, String, Option<i32>) {
    (
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
        out.status.code(),
    )
}

/// A compiled program's command, with one worker, which runs tasks in the
/// order the VM does.
fn one_worker(exe: &Path) -> Command {
    let mut command = Command::new(exe);
    command.env("AJA_THREADS", "1");
    command
}

/// A compiled program's command, with `threads` workers, collecting at
/// every allocation and ending every turn at its first safepoint if
/// `stress`.
fn workers(exe: &Path, threads: usize, stress: bool) -> Command {
    let mut command = Command::new(exe);
    command.env("AJA_THREADS", threads.to_string());
    if stress {
        command.env("AJA_STRESS", "1");
    }
    command
}

/// Check that `file`, given `args` and `input`, does the same compiled as
/// on the VM: what it prints, the error that stops it, and its status. On
/// one worker, so that its tasks run in the same order.
fn same_as_vm(file: &Path, dir: &Dir, args: &[&str], input: &str) {
    let exe = build(file, dir);
    let vm = run(aja().arg(file).args(args), input);
    let native = run(one_worker(&exe).args(args), input);
    assert_eq!(
        outcome(&native),
        outcome(&vm),
        "{} compiled (left) and on the VM (right)",
        file.display()
    );
}

#[test]
fn packed_and_nested_structs_agree_with_the_vm() {
    let dir = Dir::new("packed-structs");
    let file = dir.program(
        r#"
struct Color { r: u8, g: u8, b: u8, a: u8 }
struct Inner { a: u32, b: u32, c: i16 }
struct Outer { x: u32, inner: Inner, on: bool }
struct Tile { id: u32, solid: bool, tint: Color, depth: i16, light: i8, big: u64 }
struct Pair { lo: Color, hi: Color, at: float }
struct Wide { a: int, b: int, c: int, flag: bool }

fn color(i: int) -> Color {
    Color { r: i.wrap_to_u8(), g: (i * 7).wrap_to_u8(), b: 255, a: (0 - i).wrap_to_u8() }
}

fn tile(i: int) -> Tile {
    Tile {
        id: (i * 65537).wrap_to_u32(),
        solid: i % 3 == 0,
        tint: color(i),
        depth: (0 - i * 300).wrap_to_i16(),
        light: (0 - i).wrap_to_i8(),
        big: 18446744073709551615,
    }
}

fn main() {
    var tiles: List<Tile> = [];
    var sum = 0;
    for i in 0..2000 {
        let t = tile(i);
        let u = Tile { depth: t.depth.wrapping_add(1), ..t };
        match u {
            Tile { tint: Color { r, a, .. }, light, solid: true, .. } => {
                sum = sum + r.to_int() + a.to_int() + light.to_int();
            }
            _ => { sum = sum + u.depth.to_int(); }
        }
        if i % 400 == 0 { tiles = tiles.push(u); }
    }
    println(sum);
    println(tiles);
    let o = Outer { x: 4294967295, inner: Inner { a: 4294967295, b: 7, c: -2 }, on: true };
    let p = Outer { inner: Inner { c: 3, ..o.inner }, ..o };
    println(o, o.inner.c, p.inner.c, p.inner.a, o == p, o > p);
    let pair = Pair { lo: color(3), hi: Color { a: 1, ..color(4) }, at: -0.0 };
    println(pair, pair.hi.g, pair == Pair { at: 0.0, ..pair });
    let w = Wide { a: 1, b: 2, c: 3, flag: true };
    println(w, w.flag);
}
"#,
    );
    same_as_vm(&file, &dir, &[], "");
    let exe = build(&file, &dir);
    let stressed = run(&mut workers(&exe, 4, true), "");
    let vm = run(aja().arg(&file), "");
    assert_eq!(outcome(&stressed), outcome(&vm));
}

#[test]
fn polling_tasks_agrees_with_the_vm_on_many_workers() {
    let dir = Dir::new("task-poll");
    let file = dir.program(
        r#"
import std::task;
import std::channel;

fn fib(n: int) -> int { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }

fn main() {
    let (tx, rx) = channel::new(0);
    task::scope(fn(s) {
        let gated = s.spawn(fn() -> int { match rx.recv() { Some(n) => n * 2, None => 0 } });
        println(gated.done(), gated.poll());
        let _ = tx.send(21);
        // Spin like a frame loop while the tasks run. Small jobs: under
        // stress every poll collects, on every worker.
        let jobs = [s.spawn(fn() { fib(12) }), s.spawn(fn() { fib(13) })];
        var frames = 0;
        while !(gated.done() && jobs[0].done() && jobs[1].done()) { frames = frames + 1; }
        println(gated.poll(), jobs[0].poll(), jobs[1].poll(), frames >= 0);
        let stopped = s.spawn(fn() -> int { match rx.recv() { Some(n) => n, None => 0 } });
        s.cancel();
        let _ = stopped.try_join();
        println(stopped.done(), stopped.poll());
    });
}
"#,
    );
    same_as_vm(&file, &dir, &[], "");
    let exe = build(&file, &dir);
    let stressed = run(&mut workers(&exe, 4, true), "");
    let vm = run(aja().arg(&file), "");
    assert_eq!(outcome(&stressed), outcome(&vm));
}

#[test]
fn short_sleeps_in_an_idle_program_wake_on_time() {
    let dir = Dir::new("sleep-precision");
    let file = dir.program(
        r#"
import std::time;
import std::time::{Duration, Instant};

fn main() {
    var late: List<int> = [];
    for i in 0..60 {
        let deadline = Instant::now().add(Duration::from_micros(3000));
        time::sleep_until(deadline);
        late = late.push(Instant::now().since(deadline).as_micros());
    }
    let sorted = late.sort();
    // Waiting on the system's coarse timer, as idle workers do, a 3 ms
    // sleep on Windows woke about 12 ms late.
    println(sorted[30] < 4000, sorted[0] >= 0);
}
"#,
    );
    let exe = build(&file, &dir);
    for threads in [1, 4] {
        let out = run(&mut workers(&exe, threads, false), "");
        assert_eq!(
            outcome(&out),
            ("true true\n".into(), String::new(), Some(0)),
            "{threads} workers"
        );
    }
}

#[test]
fn nested_packed_structs_cross_into_c_and_back() {
    let dir = Dir::new("packed-c");
    std::fs::write(
        dir.0.join("packed.h"),
        r#"
typedef struct { unsigned char r, g, b, a; } Color;
typedef struct { uint32_t id; int32_t width, height, mipmaps, format; } Texture;
typedef struct { Texture texture; Color tint; } Sprite;
static Sprite make_sprite(uint32_t id, Color tint) {
    return (Sprite){ { id, -640, 480, 1, 7 }, tint };
}
static int64_t area(Sprite s) {
    return s.tint.a == 128 && s.texture.format == 7
        ? (int64_t)s.texture.width * s.texture.height : -1;
}
static Color brighten(Color c, Sprite s) {
    return (Color){ c.r + 1, s.tint.g, s.tint.b, (unsigned char)s.texture.id };
}
"#,
    )
    .unwrap();
    let file = dir.program(
        r#"
struct Color { r: u8, g: u8, b: u8, a: u8 }
struct Texture { id: u32, width: i32, height: i32, mipmaps: i32, format: i32 }
struct Sprite { texture: Texture, tint: Color }
extern "packed.h" fn make_sprite(id: u32, tint: Color) -> Sprite;
extern "packed.h" fn area(s: Sprite) -> int;
extern "packed.h" fn brighten(c: Color, s: Sprite) -> Color;
fn main() {
    let tint = Color { r: 9, g: 8, b: 7, a: 128 };
    let s = make_sprite(4294967295, tint);
    assert(s.texture.id == 4294967295 && s.texture.width == -640);
    assert(s.tint == tint && s.texture.format == 7);
    assert(area(s) == -307200);
    let mine = Sprite { texture: Texture { id: 300, ..s.texture }, tint };
    assert(area(mine) == -307200);
    let f = brighten;
    assert(f(tint, mine) == Color { r: 10, g: 8, b: 7, a: 44 });
    assert(brighten(tint, mine) == f(tint, mine));
    println(s);
}
"#,
    );
    let out = aja()
        .arg("run")
        .arg("-I")
        .arg(&dir.0)
        .arg(file)
        .env("AJA_STRESS", "1")
        .output()
        .unwrap();
    assert_eq!(
        outcome(&out),
        (
            "Sprite { texture: Texture { id: 4294967295, width: -640, height: 480, mipmaps: 1, \
             format: 7 }, tint: Color { r: 9, g: 8, b: 7, a: 128 } }\n"
                .into(),
            String::new(),
            Some(0)
        )
    );
}

#[test]
fn buffers_and_arrays_agree_with_the_vm() {
    let dir = Dir::new("buffers");
    let file = dir.program(
        r#"
import std::task;
import std::channel;
struct Vec3 { x: float, y: float, z: float }
struct Color { r: u8, g: u8, b: u8, a: u8 }
struct Named { name: str, at: Vec3 }

fn main() {
    let points = Buffer::with_capacity(16);
    let colors: Buffer<Color> = Buffer::new();
    let names = Buffer::new();
    for i in 0..3000 {
        points.push(Vec3 { x: i.to_float(), y: -0.0, z: 0.5 });
        colors.push(Color { r: i.wrap_to_u8(), g: 2, b: 3, a: 255 });
        if i % 500 == 0 { names.push(Named { name: "p{i}", at: points[i] }); }
    }
    points.set(1, Vec3 { x: -1.0, y: 1.0, z: 1.0 });
    println(points.len(), points[1], points[2999], colors[300], names);
    let (tx, rx) = channel::new(2);
    task::scope(fn(s) {
        for t in 0..2 {
            s.spawn(fn() {
                let mine = Buffer::filled(t, 2);
                for i in 0..5000 { mine.push(i % 7); }
                let _ = tx.send(mine.freeze());
            });
        }
    });
    tx.close();
    var total = 0;
    for a in rx { for x in a { total = total + x; } }
    let frozen = names.freeze();
    println(total, frozen.len(), names.len(), frozen[3].name, frozen == frozen.to_buffer().freeze());
    let floats = Buffer::from([1.5, 2.5]);
    println(floats.pop(), floats, Array::from([[1], [2, 3]]), floats.to_list());
    let empty: Buffer<int> = Buffer::new();
    let joined: Buffer<Vec3> = Buffer::new();
    joined.append(points.freeze());
    joined.append(Array::from([Vec3 { x: 9.0, y: 9.0, z: 9.0 }]));
    let hues: Buffer<Color> = Buffer::with_capacity(4);
    hues.append(colors.freeze());
    hues.append(hues.freeze());
    println(joined.len(), joined[1], joined[3000], hues.len(), hues[300]);
    println(empty[0]);
}
"#,
    );
    same_as_vm(&file, &dir, &[], "");
    let exe = build(&file, &dir);
    let stressed = run(&mut workers(&exe, 4, true), "");
    let vm = run(aja().arg(&file), "");
    assert_eq!(outcome(&stressed), outcome(&vm));
    assert!(outcome(&vm)
        .1
        .contains("index 0 is out of range for a buffer of length 0"));
}

#[test]
fn arrays_cross_into_c_as_c_arrays() {
    let dir = Dir::new("arrays-c");
    std::fs::write(
        dir.0.join("arrays.h"),
        r#"
typedef struct { float x, y, z; } Vec3;
typedef struct { unsigned char r, g, b, a; } Color;
typedef struct { Vec3 p; Color c; _Bool on; } Vert;
static double total(int64_t n, const double *xs) {
    double t = 0;
    for (int64_t i = 0; i < n; i++) t += xs[i];
    return t;
}
static int64_t score(int64_t n, const Vert *v, const int32_t *ids, int64_t m) {
    int64_t k = 0;
    for (int64_t i = 0; i < n; i++)
        if (v[i].on && v[i].c.a == 7 && v[i].p.y == 0.5f) k += ids[i % m] + (int64_t)v[i].p.x;
    return k;
}
static int64_t trues(int64_t n, const _Bool *b) {
    int64_t k = 0;
    for (int64_t i = 0; i < n; i++) k += b[i];
    return k;
}
static Vec3 last(int64_t n, const Vec3 *v) { return v[n - 1]; }
typedef struct { float x, y, z; } V3f;
typedef struct { Color c; short d; _Bool on; } Pix;
static double sum3(int64_t n, const V3f *v) {
    double t = 0;
    for (int64_t i = 0; i < n; i++) t += v[i].x + 10 * v[i].y + 100 * v[i].z;
    return t;
}
static int64_t pixels(int64_t n, const Pix *p) {
    int64_t k = 0;
    for (int64_t i = 0; i < n; i++) if (p[i].on) k += p[i].c.r + p[i].c.a + p[i].d;
    return k;
}
"#,
    )
    .unwrap();
    let file = dir.program(
        r#"
struct Vec3 { x: float, y: float, z: float }
struct Color { r: u8, g: u8, b: u8, a: u8 }
struct Vert { p: Vec3, c: Color, on: bool }
extern "arrays.h" fn total(n: int, xs: Array<float>) -> float;
extern "arrays.h" fn score(n: int, v: Array<Vert>, ids: Array<i32>, m: int) -> int;
extern "arrays.h" fn trues(n: int, b: Array<bool>) -> int;
extern "arrays.h" fn last(n: int, v: Array<Vec3>) -> Vec3;
struct V3f { x: f32, y: f32, z: f32 }
struct Pix { c: Color, d: i16, on: bool }
extern "arrays.h" fn sum3(n: int, v: Array<V3f>) -> float;
extern "arrays.h" fn pixels(n: int, p: Array<Pix>) -> int;
fn main() {
    let fs: Buffer<V3f> = Buffer::new();
    for i in 0..1000 { fs.push(V3f { x: 0.5, y: i.to_f32(), z: -0.25 }); }
    assert(sum3(1000, fs.freeze()) == 1000.0 * 0.5 + 10.0 * 499500.0 - 25000.0);
    let px = Array::from([
        Pix { c: Color { r: 1, g: 2, b: 3, a: 255 }, d: -300, on: true },
        Pix { c: Color { r: 9, g: 9, b: 9, a: 9 }, d: 5, on: false },
        Pix { c: Color { r: 200, g: 0, b: 0, a: 0 }, d: 32767, on: true },
    ]);
    assert(pixels(px.len(), px) == 1 + 255 - 300 + 200 + 32767);
    let xs = Buffer::new();
    for i in 0..1000 { xs.push(i.to_float()); }
    let a = xs.freeze();
    assert(total(a.len(), a) == 499500.0);
    let f = total;
    assert(f(0, Array::from([])) == 0.0 && f(2, Array::from([1.5, 2.0])) == 3.5);
    let vs = Buffer::new();
    for i in 0..10 {
        vs.push(Vert { p: Vec3 { x: i.to_float(), y: 0.5, z: 0.0 },
            c: Color { r: 1, g: 2, b: 3, a: 7 }, on: i % 2 == 0 });
    }
    let ids: Array<i32> = Array::from([10, 20, 30]);
    let verts = vs.freeze();
    assert(score(verts.len(), verts, ids, ids.len()) == 120);
    let g = score;
    assert(g(verts.len(), verts, ids, ids.len()) == 120);
    assert(trues(3, Array::from([true, false, true])) == 2);
    let ps = Array::from([Vec3 { x: 1.0, y: 2.0, z: 3.0 }, Vec3 { x: 4.0, y: 5.0, z: -6.0 }]);
    assert(last(ps.len(), ps) == Vec3 { x: 4.0, y: 5.0, z: -6.0 });
    println("ok");
}
"#,
    );
    let out = aja()
        .arg("run")
        .arg("-I")
        .arg(&dir.0)
        .arg(file)
        .env("AJA_STRESS", "1")
        .output()
        .unwrap();
    assert_eq!(
        outcome(&out),
        ("ok\n".to_string(), String::new(), Some(0)),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn f32_agrees_with_the_vm() {
    let dir = Dir::new("f32");
    let file = dir.program(
        r#"
struct V3 { x: f32, y: f32, z: f32 }
struct Rect { x: f32, y: f32, w: f32, h: f32 }
struct Mixed { at: V3, scale: float, id: u16, on: bool }

fn len(v: V3) -> f32 { (v.x * v.x + v.y * v.y + v.z * v.z).sqrt() }

fn main() {
    let a: f32 = 0.1;
    println(a, a + 0.2, a * 3.0, a / 7.0, a % 0.03, -a, a < 0.2, a == 0.1, 1.0.to_f32() / 3.0);
    let big: f32 = 16777216.0;
    println(big + 1.0, (0.0 / 0.0).to_f32().is_nan(), 7.to_f32(), (2.5).to_f32().to_float());
    var acc: f32 = 0.0;
    var r = Rect { x: 0.0, y: 0.0, w: 2.0, h: 1.0 };
    for i in 0..20000 {
        acc = acc + 0.001;
        r = Rect { x: r.x + 0.25, w: r.w * 1.0001, ..r };
        if i % 5000 == 0 { println(acc, r); }
    }
    let v = V3 { x: 3.0, y: 4.0, z: 12.0 };
    let m = Mixed { at: v, scale: 0.1, id: 65535, on: true };
    println(len(v), m, m.at.z, m == Mixed { scale: 0.1, ..m });
    let b: Buffer<f32> = Buffer::filled(0.5, 3);
    b.push(0.1);
    println(b, b.freeze()[3]);
    let q: f32 = (1.0 / 0.0).to_f32();
    println(q.to_int());
}
"#,
    );
    same_as_vm(&file, &dir, &[], "");
    let exe = build(&file, &dir);
    let stressed = run(&mut workers(&exe, 4, true), "");
    let vm = run(aja().arg(&file), "");
    assert_eq!(outcome(&stressed), outcome(&vm));
    assert!(
        outcome(&vm).1.contains("inf can't be converted to an int"),
        "{:?}",
        outcome(&vm)
    );
}

#[test]
fn f32_crosses_into_c_as_float() {
    let dir = Dir::new("f32-c");
    std::fs::write(
        dir.0.join("single.h"),
        r#"
typedef struct { float x, y, z; } V3;
typedef struct { V3 p; double w; float s; } Mixed;
static float scale(float a, double b) { return a * (float)b; }
static V3 cross(V3 a, V3 b) {
    return (V3){ a.y*b.z - a.z*b.y, a.z*b.x - a.x*b.z, a.x*b.y - a.y*b.x };
}
static Mixed mix(V3 p, float s) { return (Mixed){ p, 0.1, s }; }
static float sum(int64_t n, const float *xs) {
    float t = 0;
    for (int64_t i = 0; i < n; i++) t += xs[i];
    return t;
}
static float third(void) { return 1.0f / 3.0f; }
static int64_t is_tenth(float x) { return x == 0.1f; }
"#,
    )
    .unwrap();
    let file = dir.program(
        r#"
struct V3 { x: f32, y: f32, z: f32 }
struct Mixed { p: V3, w: float, s: f32 }
extern "single.h" fn scale(a: f32, b: float) -> f32;
extern "single.h" fn cross(a: V3, b: V3) -> V3;
extern "single.h" fn mix(p: V3, s: f32) -> Mixed;
extern "single.h" fn sum(n: int, xs: Array<f32>) -> f32;
extern "single.h" fn third() -> f32;
extern "single.h" fn is_tenth(x: f32) -> int;
fn main() {
    let x = V3 { x: 1.0, y: 0.0, z: 0.0 };
    let y = V3 { x: 0.0, y: 1.0, z: 0.0 };
    let one: f32 = 1.0;
    assert(third() == one / 3.0 && is_tenth(0.1) == 1);
    assert(scale(2.5, 2.0) == 5.0 && cross(x, y) == V3 { x: 0.0, y: 0.0, z: 1.0 });
    let m = mix(x, 0.1);
    assert(m.p == x && m.w == 0.1 && m.s == 0.1);
    let f = cross;
    let g = scale;
    let h = third;
    assert(f(y, x).z == -1.0 && g(2.5, 2.0) == 5.0 && h() == third());
    let unboxed: Buffer<f32> = Buffer::from([0.1, 0.2, 0.3]);
    let a = unboxed.freeze();
    let s = sum(a.len(), a);
    let expected: f32 = 0.1 + 0.2 + 0.3;
    assert(s == expected && (sum)(a.len(), a) == s);
    println("ok", m);
}
"#,
    );
    let out = aja()
        .arg("run")
        .arg("-I")
        .arg(&dir.0)
        .arg(file)
        .env("AJA_STRESS", "1")
        .output()
        .unwrap();
    assert_eq!(
        outcome(&out),
        (
            "ok Mixed { p: V3 { x: 1.0, y: 0.0, z: 0.0 }, w: 0.1, s: 0.1 }\n".to_string(),
            String::new(),
            Some(0)
        ),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn math_and_seeded_random_work_on_both_backends() {
    let dir = Dir::new("math-random");
    let file = dir.program(
        r#"
import std::math;
import std::random;

fn main() {
    assert(math::sin(math::radians(90.0)) == 1.0);
    assert(math::cos(math::TAU) == 1.0);
    assert((math::degrees(math::atan2(1.0, -1.0)) - 135.0).abs() < 0.000001);
    assert(math::hypot(3.0, 4.0) == 5.0);
    assert(math::pow(2.0, 3.0) == 8.0);
    assert(math::sqrt(-1.0).is_nan());
    assert(math::lerp(-4.0, 4.0, 0.25) == -2.0);
    let empty: List<int> = [];
    assert(random::choice(empty) == None);
    assert(random::choice(["one"]) == Some("one"));
    let cards = [1, 2, 3, 4, 5, 6];
    random::seed(-42);
    let deck = random::shuffle(cards);
    assert(deck.sort() == cards);
    random::seed(-42);
    assert(random::shuffle(cards) == deck);
    println(deck, random::bool(), random::float());
    for i in 0..100 {
        let n = random::int(-3, 4);
        assert(n >= -3 && n < 4);
        let x = random::float();
        assert(x >= 0.0 && x < 1.0);
    }
    println(random::int(-9223372036854775808, 9223372036854775807));
}
"#,
    );
    let vm = aja().arg(&file).output().unwrap();
    assert!(
        vm.status.success(),
        "{}",
        String::from_utf8_lossy(&vm.stderr)
    );
    let native = Command::new(build(&file, &dir)).output().unwrap();
    assert_eq!(outcome(&native), outcome(&vm));
}

/// The examples that print nothing that depends on how long they took or
/// which port they were given.
#[test]
fn examples_run_the_same_compiled() {
    let dir = Dir::new("examples");
    for name in [
        "closures",
        "collections",
        "data",
        "defer",
        "fizzbuzz",
        "generics",
        "hello",
        "inference",
        "iterators",
        "lists",
        "integers",
        "math",
        "methods",
        "recursion",
        "results",
        "strings",
        "traits",
        "tuples",
        "modules/main",
        "fs/watch",
        "channels",
        "tasks",
        "shutdown",
        "http",
        "errors/cancelled_join",
        "errors/deadlock",
        "errors/scope_ended",
        "errors/task_failure",
        "errors/assert",
        "errors/call_trace",
        "errors/overflow",
        "errors/narrow_overflow",
    ] {
        same_as_vm(
            &Path::new("../../examples").join(format!("{name}.aja")),
            &dir,
            &[],
            "",
        );
    }
}

#[test]
fn compiled_gc_trace_reports_mark_sweep_and_drop() {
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
    let exe = build(&file, &dir);
    let out = run(one_worker(&exe).env("AJA_GC", "trace"), "");
    let (stdout, stderr, status) = outcome(&out);
    assert_eq!(status, Some(0));
    assert_eq!(stdout, "248890\n");
    let line = stderr
        .lines()
        .find(|l| l.starts_with("gc #") && l.contains(" mark "))
        .unwrap_or_else(|| panic!("no collection trace in {stderr}"));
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
        stderr.lines().any(|l| l.starts_with("gc #")
            && l.contains(" drop ")
            && l.contains(" garbage objects")),
        "{stderr}"
    );
}

#[test]
fn a_compiled_program_gets_its_arguments_and_input() {
    let dir = Dir::new("io");
    let file = dir.program(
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
    same_as_vm(&file, &dir, &["8080", "-v", "--port=1"], "one\ntwo\n");
    let out = run(&mut Command::new(build(&file, &dir)), "one\n");
    assert_eq!(
        outcome(&out),
        ("[]\n> one\n".into(), String::new(), Some(0))
    );
}

#[test]
fn compiled_tail_calls_run_in_constant_space() {
    let dir = Dir::new("tail");
    let file = dir.program(
        "fn count(n: int, acc: int) -> int {
    if n == 0 { return acc; }
    count(n - 1, acc + 1)
}
fn even(n: int) -> bool { if n == 0 { true } else { odd(n - 1) } }
fn odd(n: int) -> bool { if n == 0 { false } else { even(n - 1) } }
fn main() {
    // Far deeper than the call stack could go.
    println(count(30_000_000, 0), even(30_000_001));
    // Through a function value, too.
    let loop_ = fn(f: (int, int) -> int) -> int { f(30_000_000, 1) };
    println(loop_(count));
}
",
    );
    let out = run(&mut Command::new(build(&file, &dir)), "");
    assert_eq!(
        outcome(&out),
        ("30000000 false\n30000001\n".into(), String::new(), Some(0))
    );
}

#[test]
fn a_compiled_program_that_recurses_too_deep_stops_with_an_error() {
    let dir = Dir::new("deep");
    let file = dir.program(
        "fn down(n: int) -> int {
    if n == 0 { return 0; }
    1 + down(n - 1)
}
fn main() {
    println(down(100_000));
    println(down(1_000_000_000));
}
",
    );
    let (stdout, stderr, status) = outcome(&run(&mut Command::new(build(&file, &dir)), ""));
    assert_eq!(stdout, "100000\n");
    assert_eq!(status, Some(1), "{stderr}");
    assert!(
        stderr.starts_with("error: stack overflow: the call stack has grown past 256 MB\n"),
        "{stderr}"
    );
    assert!(stderr.contains("1 + down(n - 1)"), "{stderr}");
    assert!(
        stderr.contains("in function 'down', called at line 7, column 13"),
        "{stderr}"
    );
}

#[test]
fn compiled_errors_and_garbage_collection_match_the_vm() {
    let dir = Dir::new("errors");
    // Enough garbage for the collector to run many times, with live
    // values in registers, closures, cells, and lists across it; then a
    // `main` that returns an error.
    let file = dir.program(
        "struct Point { x: int, y: float }
enum Shape { Dot, Line(Point, Point) }
fn churn(n: int) -> List<str> {
    var kept: List<str> = [];
    var total = 0;
    let add = fn(k: int) { total = total + k; };
    for i in 0..n {
        let p = Point { x: i, y: 0.5 };
        let s = Shape::Line(p, Point { x: i + 1, y: 1.5 });
        let text = \"point {p.x} of {n}\";
        match s {
            Shape::Line(a, b) => add(b.x - a.x),
            Shape::Dot => add(0),
        }
        if i % 5000 == 0 { kept = kept.push(text); }
    }
    kept.push(\"total {total}\")
}
fn check(n: int) -> Result<int, str> {
    if n > 2 { Err(\"too many: {n}\") } else { Ok(n) }
}
fn main() -> Result<void, str> {
    println(churn(20_000));
    println(check(1)?, 7 % -1, -7 / 2, 7.5 % 2.0, 1 < 2, \"a\" < \"b\", [1, 2] == [1, 2]);
    let bits = churn(3).len();
    println(bits & 6, bits | 8, bits << 60, -bits >> 1, 3 << 63, -1 >> 63, 6 & 1 == 0);
    println(bits ^ 0xff, ~bits, ~-1, bits & ~1);
    check(3)?;
    Ok(void)
}
",
    );
    same_as_vm(&file, &dir, &[], "");

    for (code, message) in [
        (
            "let xs = [1, 2, 3]; println(xs[3]);",
            "error: index 3 is out of range",
        ),
        ("println(1 / (1 - 1));", "error: division by zero"),
        (
            "println(9223372036854775807 * 2);",
            "error: integer overflow in '*'",
        ),
        (
            "let n = 64; println(1 << n);",
            "error: shift amount out of range in '<<': it must be from 0 to 63",
        ),
        (
            "let n = -1; println(1 >> n);",
            "error: shift amount out of range in '>>': it must be from 0 to 63",
        ),
    ] {
        let file = dir.program(&format!("fn main() {{ {code} }}\n"));
        same_as_vm(&file, &dir, &[], "");
        let (_, stderr, _) = outcome(&run(&mut Command::new(build(&file, &dir)), ""));
        assert!(stderr.starts_with(message), "{stderr}");
    }
}

/// Tasks that are cancelled while they compute, sleep, wait in a scope of
/// their own, and run deferred code, then tasks that share a channel.
const TASKS: &str = r#"import std::task;
import std::channel;
import std::time;

fn worker(name: str, n: int) -> int {
    defer println("{name}: outer cleanup");
    var total = 0;
    for i in 0..n {
        defer { total = total + 1; }
        if i % 1000 == 0 { sleep(1); }
    }
    println("{name}: finished");
    total
}

fn slow_cleanup(name: str) {
    defer {
        // Deferred code runs to its end even when cancelled, waits included.
        sleep(5);
        var k = 0;
        while k < 5000 { k = k + 1; }
        println("{name}: slow cleanup done {k}");
    }
    sleep(10_000);
    println("{name}: never");
}

fn fib(n: int) -> int { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }

fn main() {
    let got = task::scope(fn(s) {
        let a = s.spawn(fn() { worker("a", 3000) });
        let b = s.spawn(fn() { worker("b", 100_000_000) });
        let c = s.spawn(fn() { slow_cleanup("c") });
        let d = s.spawn(fn() { fib(20) });
        let e = s.spawn(fn() {
            task::scope(fn(inner) {
                let x = inner.spawn(fn() { slow_cleanup("e.x") });
                defer println("e: leaving inner scope");
                sleep(10_000);
                0
            })
        });
        let first = a.join();
        println("a gave", first, "d gave", d.join());
        s.cancel();
        println(b.try_join(), c.try_join(), e.try_join());
        first
    });
    println("scope gave", got);

    let (tx, rx) = channel::new(2);
    let sum = task::scope(fn(s) {
        for w in 0..4 {
            s.spawn(fn() {
                for i in 0..2000 { tx.send(w * 10_000 + i); }
            });
        }
        let reader = s.spawn(fn() {
            var total = 0;
            var strings: List<str> = [];
            for n in 0..8000 {
                let v = rx.recv();
                match v {
                    Some(x) => { total = total + x; }
                    None => {}
                }
                if n % 500 == 0 { strings = strings.push("at {n}: {total}"); }
            }
            println(strings.len());
            total
        });
        reader.join()
    });
    println("sum", sum);
}
"#;

#[test]
fn compiled_tasks_are_cancelled_and_cleaned_up_as_on_the_vm() {
    let dir = Dir::new("tasks");
    let file = dir.program(TASKS);
    same_as_vm(&file, &dir, &[], "");

    // And the same when every turn ends at its first safepoint and every
    // allocation collects.
    let exe = build(&file, &dir);
    let usual = run(&mut one_worker(&exe), "");
    let stressed = run(one_worker(&exe).env("AJA_STRESS", "1"), "");
    assert_eq!(outcome(&stressed), outcome(&usual));
    assert_eq!(usual.status.code(), Some(0));

    // On several workers, tasks run at once, so the lines come in another
    // order; but they are the same lines.
    for stress in [false, true] {
        let out = run(&mut workers(&exe, 4, stress), "");
        assert_eq!(
            sorted_outcome(&out),
            sorted_outcome(&usual),
            "on 4 workers, stressed: {stress}"
        );
    }
}

/// What a run printed, its lines sorted, and how it ended: what doesn't
/// depend on which of the tasks running at once prints first.
fn sorted_outcome(out: &Output) -> (Vec<String>, String, Option<i32>) {
    let (stdout, stderr, status) = outcome(out);
    let mut lines: Vec<String> = stdout.lines().map(String::from).collect();
    lines.sort();
    (lines, stderr, status)
}

/// The examples print the same lines on several workers, in some order,
/// as on the VM, whether or not every allocation collects and every turn
/// ends at its first safepoint.
#[test]
fn compiled_examples_print_the_same_on_several_workers() {
    let dir = Dir::new("workers");
    // Not `channels`, which reports the longest of words that tie, nor
    // `errors/deadlock`, which reports the task that waited last.
    for name in [
        "tasks",
        "shutdown",
        "http",
        "defer",
        "closures",
        "collections",
        "fs/watch",
        "errors/task_failure",
        "errors/cancelled_join",
        "errors/scope_ended",
    ] {
        let file = Path::new("../../examples").join(format!("{name}.aja"));
        let exe = build(&file, &dir);
        let vm = run(aja().arg(&file), "");
        for stress in [false, true] {
            let out = run(&mut workers(&exe, 4, stress), "");
            assert_eq!(
                sorted_outcome(&out),
                sorted_outcome(&vm),
                "{name} on 4 workers (left) and on the VM (right), stressed: {stress}"
            );
        }
    }
    // Every task waits for another however they ran.
    let exe = build(Path::new("../../examples/errors/deadlock.aja"), &dir);
    let out = run(&mut workers(&exe, 4, false), "");
    let (_, stderr, status) = outcome(&out);
    assert!(stderr.starts_with("error: deadlock: "), "{stderr}");
    assert_eq!(status, Some(1));
}

/// Tasks that allocate as they compute, so that every worker stops for
/// collections, and pass their results over channels: `SIZE` strings
/// each, ten times.
const BUSY: &str = r#"import std::task;
import std::channel;

fn churn(seed: int, n: int) -> int {
    var xs: List<str> = [];
    var total = 0;
    for i in 0..n {
        xs = xs.push("{seed}:{i}");
        if xs.len() == 100 {
            for x in xs { total = total + x.len(); }
            xs = [];
        }
    }
    total
}

fn main() {
    let (tx, rx) = channel::new(4);
    let total = task::scope(fn(s) {
        for w in 0..12 {
            s.spawn(fn() {
                for round in 0..10 { tx.send(churn(w * 100 + round, SIZE)); }
            });
        }
        var sum = 0;
        for i in 0..120 { sum = sum + rx.recv().unwrap_or(0); }
        sum
    });
    println(total);
}
"#;

#[test]
fn compiled_tasks_allocate_and_collect_on_several_workers() {
    // Big enough for many collections; small enough to collect at every
    // allocation in a stressed run.
    for (size, runs) in [
        ("2000", &[(4, false), (8, false)][..]),
        ("60", &[(4, true), (8, true)][..]),
    ] {
        let dir = Dir::new(&format!("busy-{size}"));
        let file = dir.program(&BUSY.replace("SIZE", size));
        let exe = build(&file, &dir);
        let vm = run(aja().arg(&file), "");
        assert_eq!(vm.status.code(), Some(0));
        for &(threads, stress) in runs {
            let out = run(&mut workers(&exe, threads, stress), "");
            assert_eq!(
                outcome(&out),
                outcome(&vm),
                "size {size} on {threads} workers, stressed: {stress}"
            );
        }
    }
}

const CHANNELS: &str = r#"import std::task;
import std::channel;

// A pipeline with a producer, four workers, and a consumer, over buffered
// and unbuffered channels that are closed when done.
fn pipeline(n: int, cap: int) -> int {
    let (atx, arx) = channel::new(cap);
    let (btx, brx) = channel::new(cap);
    task::scope(fn(s) {
        s.spawn(fn() { for i in 0..n { atx.send(i); } atx.close(); });
        for _ in 0..4 {
            s.spawn(fn() {
                var going = true;
                while going {
                    match arx.recv() { Some(v) => { btx.send(v * 2); }, None => { going = false; } }
                }
            });
        }
        var sum = 0;
        for _ in 0..n { match brx.recv() { Some(v) => { sum = sum + v; }, None => {} } }
        sum
    })
}

// Scopes cancelled while their tasks send and receive, or are about to:
// every wait must end.
fn cancelled(n: int) -> int {
    var ended = 0;
    for _ in 0..n {
        let (tx, rx) = channel::new(0);
        task::scope(fn(c) {
            c.spawn(fn() { rx.recv(); });
            c.spawn(fn() { tx.send(1); tx.send(2); });
            c.spawn(fn() { rx.recv(); });
            c.cancel();
        });
        ended = ended + 1;
    }
    ended
}

fn main() {
    var total = 0;
    for round in 0..ROUNDS { total = total + pipeline(ITEMS, round % 3); }
    println("pipeline {total}");
    println("cancelled {cancelled(CANCELS)}");
}
"#;

/// Channels used by tasks on several workers, which send and receive
/// without the scheduler's lock: every value arrives once, and a task
/// cancelled as it starts to wait stops waiting. Each run is repeated, as
/// what goes wrong depends on how the workers' steps interleave.
#[test]
fn compiled_channels_work_across_several_workers() {
    for (sizes, runs) in [
        (
            ("2000", "20", "3000"),
            &[(2, false), (4, false), (8, false)][..],
        ),
        (("50", "3", "30"), &[(4, true)][..]),
    ] {
        let (items, rounds, cancels) = sizes;
        let dir = Dir::new(&format!("channels-{items}"));
        let program = CHANNELS
            .replace("ITEMS", items)
            .replace("ROUNDS", rounds)
            .replace("CANCELS", cancels);
        let file = dir.program(&program);
        let exe = build(&file, &dir);
        let vm = run(aja().arg(&file), "");
        assert_eq!(vm.status.code(), Some(0), "{}", outcome(&vm).1);
        for &(threads, stress) in runs {
            for _ in 0..3 {
                let out = run(&mut workers(&exe, threads, stress), "");
                assert_eq!(
                    outcome(&out),
                    outcome(&vm),
                    "{items} items on {threads} workers, stressed: {stress}"
                );
            }
        }
    }
}

/// A task waiting for input doesn't keep the others from collecting: the
/// worker it is on counts as stopped while it waits.
#[test]
fn a_compiled_task_waiting_for_input_lets_the_others_collect() {
    use std::io::{BufRead, BufReader};
    use std::sync::mpsc;
    use std::time::Duration;

    let dir = Dir::new("blocked");
    let file = dir.program(
        r#"import std::task;
import std::io;

fn churn(n: int) -> int {
    var total = 0;
    for i in 0..n { total = total + "{i}".len(); }
    total
}

fn main() {
    task::scope(fn(s) {
        let reader = s.spawn(fn() { io::stdin().read_line() });
        let busy = s.spawn(fn() { churn(2_000_000) });
        println("churned {busy.join()}");
        match reader.join() {
            Ok(Some(line)) => println("read {line}"),
            Ok(None) => println("no input"),
            Err(e) => println("failed: {e.message}"),
        }
    });
}
"#,
    );
    let exe = build(&file, &dir);
    let mut child = workers(&exe, 2, false)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("the program starts");
    // The busy task finishes, collecting many times, while the reader
    // still waits: only then is there any input.
    let (tx, rx) = mpsc::channel();
    let stdout = child.stdout.take().unwrap();
    std::thread::spawn(move || {
        for line in BufReader::new(stdout).lines() {
            let _ = tx.send(line.unwrap());
        }
    });
    let first = rx.recv_timeout(Duration::from_secs(60));
    if first.is_err() {
        child.kill().unwrap();
        panic!("the busy task didn't finish while another waited for input");
    }
    assert_eq!(first.unwrap(), "churned 12888890");
    child
        .stdin
        .take()
        .unwrap()
        .write_all(
            b"hello
",
        )
        .unwrap();
    assert_eq!(
        rx.recv_timeout(Duration::from_secs(60)).unwrap(),
        "read hello"
    );
    assert!(child.wait().unwrap().success());
}

#[test]
fn a_compiled_program_can_run_many_tasks() {
    let dir = Dir::new("many");
    let file = dir.program(
        "import std::task;
import std::channel;
fn main() {
    let (tx, rx) = channel::new(0);
    let total = task::scope(fn(s) {
        var tasks: List<task::Task<int>> = [];
        for i in 0..5000 {
            tasks = tasks.push(s.spawn(fn() { sleep(5); i }));
        }
        s.spawn(fn() { for i in 0..20000 { tx.send(i); } tx.close(); });
        var sum = 0;
        for v in rx { sum = sum + v; }
        for t in tasks { sum = sum + t.join(); }
        sum
    });
    println(total);
}
",
    );
    same_as_vm(&file, &dir, &[], "");
}

#[test]
fn compiled_examples_run_the_same_under_stress() {
    let dir = Dir::new("stress");
    // Ones whose output doesn't depend on which task runs when.
    for name in ["channels", "shutdown", "defer", "closures", "collections"] {
        let exe = build(
            &Path::new("../../examples").join(format!("{name}.aja")),
            &dir,
        );
        let usual = run(&mut one_worker(&exe), "");
        let stressed = run(one_worker(&exe).env("AJA_STRESS", "1"), "");
        assert_eq!(outcome(&stressed), outcome(&usual), "{name}");
    }
}

#[test]
fn compiled_assertions_fail_as_in_the_vm() {
    let dir = Dir::new("testing");
    let file = dir.program(
        "import std::testing::{assert_eq, assert_ne};
fn main() {
    assert_eq([1, 2], [1, 2]);
    assert_ne(\"a\", \"b\");
    println(\"so far so good\");
    assert_eq(Some(1), None);
}
test \"is left out\" { assert(false); }",
    );
    same_as_vm(&file, &dir, &[], "");
}

/// Sized integers: every operator at every width, the conversions, and the
/// errors, which compiled code checks for itself.
#[test]
fn compiled_sized_integers_do_what_the_vm_does() {
    let dir = Dir::new("sized-integers");
    let mut body = String::new();
    for (ty, a, b) in [
        ("u8", "202", "7"),
        ("u16", "51234", "9"),
        ("u32", "4000000000", "31"),
        ("u64", "18446744073709551000", "63"),
        ("i8", "-128", "7"),
        ("i16", "-32768", "15"),
        ("i32", "-2147483648", "31"),
        ("int", "-9223372036854775808", "63"),
    ] {
        body += &format!(
            "    {{
        let a: {ty} = {a};
        let b: {ty} = {b};
        println(a, b, a / b, a % b, a & b, a | b, a ^ b, ~a, ~b, a >> b, a << b, b << 1);
        println(a < b, a <= b, a > b, a >= a, a == b, a != b, b * 2 + 1 - 3);
        println(a.wrapping_add(a), a.wrapping_sub(b), a.wrapping_mul(a), b.pow(2), a.to_float());
        println({ty}::min_value(), {ty}::max_value(), \"{{a}} {{b}}\", [a, b, a].sort());
        let name = match b {{
            7 => \"seven\",
            63 => \"sixty-three\",
            _ => \"other\",
        }};
        println(name);
    }}
"
        );
    }
    body += "    let n = -200;
    let big: u64 = 18446744073709551615;
    println(n.wrap_to_u8(), n.wrap_to_i8(), n.wrap_to_u64(), n.try_to_u16(), n.try_to_i32());
    println(big.wrap_to_int(), big.try_to_int(), big.to_float(), 7.to_u64() + big / 2);
    println(n.to_i16().to_i32().to_int(), 200.to_u8().to_u16().to_u32().to_u64());
";
    let file = dir.program(&format!("fn main() {{\n{body}}}\n"));
    same_as_vm(&file, &dir, &[], "");

    for (code, message) in [
        (
            "let a: u8 = 200; println(a + 56);",
            "error: integer overflow in '+'",
        ),
        (
            "let a: u8 = 0; println(a - 1);",
            "error: integer overflow in '-'",
        ),
        (
            "let a: i16 = 200; println(a * 200);",
            "error: integer overflow in '*'",
        ),
        (
            "let a: i8 = -128; println(-a);",
            "error: integer overflow in '-'",
        ),
        (
            "let a: i32 = -2147483648; let b: i32 = -1; println(a / b);",
            "error: integer overflow in '/'",
        ),
        (
            "let a: u64 = 18446744073709551615; println(a + 1);",
            "error: integer overflow in '+'",
        ),
        (
            "let a: u64 = 0; println(a - 1);",
            "error: integer overflow in '-'",
        ),
        (
            "let a: u64 = 4294967296; println(a * a);",
            "error: integer overflow in '*'",
        ),
        (
            "let a: u64 = 1; println(a / (a - 1));",
            "error: division by zero",
        ),
        (
            "let a: u64 = 1; println(a % (a - 1));",
            "error: modulo by zero",
        ),
        (
            "let a: u16 = 1; let n: u16 = 16; println(a << n);",
            "error: shift amount out of range in '<<': it must be from 0 to 15",
        ),
        (
            "let a: u64 = 1; let n: u64 = 64; println(a >> n);",
            "error: shift amount out of range in '>>': it must be from 0 to 63",
        ),
        (
            "let n = 300; println(n.to_u8());",
            "error: 300 can't be converted to u8, whose values are from 0 to 255",
        ),
    ] {
        let file = dir.program(&format!("fn main() {{ {code} }}\n"));
        same_as_vm(&file, &dir, &[], "");
        let (_, stderr, _) = outcome(&run(&mut Command::new(build(&file, &dir)), ""));
        assert!(stderr.starts_with(message), "{stderr}");
    }
}
