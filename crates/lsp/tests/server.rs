//! The server as an editor sees it: messages in, messages out, over an
//! in-memory connection, with the program's files in a temporary directory.

use std::{path::PathBuf, thread::JoinHandle, time::Duration};

use lsp_server::{Connection, Message, Notification, Request, RequestId};
use lsp_types::Url;
use serde_json::{json, Value};

struct Client {
    conn: Connection,
    server: Option<JoinHandle<()>>,
    next_id: i32,
    dir: PathBuf,
    /// Notifications that arrived while waiting for a response.
    pending: Vec<Notification>,
}

impl Client {
    /// Start a server for a workspace holding `files`, and initialize it.
    fn new(name: &str, files: &[(&str, &str)]) -> Client {
        let dir = std::env::temp_dir().join(format!("aja-lsp-test-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        for (path, text) in files {
            let path = dir.join(path);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        let (server, client) = Connection::memory();
        let handle = std::thread::spawn(move || aja_lsp::serve(server).unwrap());
        let mut c = Client {
            conn: client,
            server: Some(handle),
            next_id: 0,
            dir: dir.clone(),
            pending: Vec::new(),
        };
        let root = Url::from_file_path(&dir).unwrap();
        let caps = c.request("initialize", json!({ "capabilities": {}, "rootUri": root }));
        assert_eq!(caps["capabilities"]["hoverProvider"], json!(true));
        c.notify("initialized", json!({}));
        c
    }

    fn uri(&self, file: &str) -> Url {
        Url::from_file_path(self.dir.join(file)).unwrap()
    }

    fn notify(&self, method: &str, params: Value) {
        let n = Notification::new(method.into(), params);
        self.conn.sender.send(Message::Notification(n)).unwrap();
    }

    fn request(&mut self, method: &str, params: Value) -> Value {
        self.next_id += 1;
        let id = RequestId::from(self.next_id);
        let r = Request::new(id.clone(), method.into(), params);
        self.conn.sender.send(Message::Request(r)).unwrap();
        loop {
            match self.recv() {
                Message::Response(r) if r.id == id => {
                    assert!(r.error.is_none(), "{method} failed: {:?}", r.error);
                    return r.result.unwrap_or(Value::Null);
                }
                Message::Notification(n) => self.pending.push(n),
                other => panic!("unexpected message: {other:?}"),
            }
        }
    }

    fn recv(&self) -> Message {
        self.conn
            .receiver
            .recv_timeout(Duration::from_secs(20))
            .expect("the server answers")
    }

    fn open(&self, file: &str, text: &str) {
        self.notify(
            "textDocument/didOpen",
            json!({ "textDocument": {
                "uri": self.uri(file), "languageId": "aja", "version": 1, "text": text
            }}),
        );
    }

    fn change(&self, file: &str, text: &str) {
        self.notify(
            "textDocument/didChange",
            json!({
                "textDocument": { "uri": self.uri(file), "version": 2 },
                "contentChanges": [{ "text": text }],
            }),
        );
    }

    /// The next diagnostics published for `file`.
    fn diagnostics(&mut self, file: &str) -> Vec<Value> {
        let uri = json!(self.uri(file));
        loop {
            let n = match self.pending.iter().position(|n| n.params["uri"] == uri) {
                Some(i) => self.pending.remove(i),
                None => match self.recv() {
                    Message::Notification(n) => n,
                    other => panic!("unexpected message: {other:?}"),
                },
            };
            if n.method == "textDocument/publishDiagnostics" && n.params["uri"] == uri {
                return n.params["diagnostics"].as_array().unwrap().clone();
            }
            self.pending.push(n);
        }
    }

    /// A request about the place `line` and `character` (from 0) in `file`.
    fn at(&mut self, method: &str, file: &str, line: u32, character: u32) -> Value {
        let mut params = json!({
            "textDocument": { "uri": self.uri(file) },
            "position": { "line": line, "character": character },
        });
        if method == "textDocument/references" {
            params["context"] = json!({ "includeDeclaration": true });
        }
        self.request(method, params)
    }

    fn hover(&mut self, file: &str, line: u32, character: u32) -> String {
        let h = self.at("textDocument/hover", file, line, character);
        let text = h["contents"]["value"].as_str().unwrap_or_default();
        text.trim_start_matches("```aja\n")
            .trim_end_matches("\n```")
            .to_string()
    }
}

impl Drop for Client {
    fn drop(&mut self) {
        if std::thread::panicking() {
            return;
        }
        self.request("shutdown", Value::Null);
        self.notify("exit", Value::Null);
        self.server.take().unwrap().join().unwrap();
        let _ = std::fs::remove_dir_all(&self.dir);
    }
}

/// The (line, character) of a range's start.
fn start(range: &Value) -> (u64, u64) {
    let s = &range["start"];
    (
        s["line"].as_u64().unwrap(),
        s["character"].as_u64().unwrap(),
    )
}

const MAIN: &str = "\
struct Point { x: int, y: int }

impl Point {
    fn norm(self) -> int {
        self.x * self.x + self.y * self.y
    }
}

fn add(a: int, b: int) -> int {
    a + b
}

fn main() {
    let p = Point { x: 3, y: 4 };
    let n = add(p.norm(), 1);
    print(n);
}
";

#[test]
fn reports_errors_as_you_type() {
    let mut c = Client::new("errors", &[]);
    c.open("main.aja", MAIN);
    assert_eq!(c.diagnostics("main.aja"), Vec::<Value>::new());

    let broken = MAIN.replace("add(p.norm(), 1)", "add(p.norm(), \"one\")");
    c.change("main.aja", &broken);
    let ds = c.diagnostics("main.aja");
    assert_eq!(ds.len(), 1, "{ds:?}");
    let message = ds[0]["message"].as_str().unwrap();
    assert!(
        message.starts_with("mismatched types: parameter 'b' of function 'add' expects int"),
        "{message}"
    );
    // `"one"` is at line 14, character 26.
    assert_eq!(start(&ds[0]["range"]), (14, 26));

    // A syntax error.
    c.change("main.aja", "fn main() {\n    let x = ;\n}\n");
    let ds = c.diagnostics("main.aja");
    assert_eq!(ds.len(), 1, "{ds:?}");
    assert_eq!(start(&ds[0]["range"]).0, 1);
}

#[test]
fn hover_shows_types_and_signatures() {
    let mut c = Client::new("hover", &[]);
    c.open("main.aja", MAIN);
    c.diagnostics("main.aja");
    // `p` in `let p = ...`.
    assert_eq!(c.hover("main.aja", 13, 8), "p: Point");
    // `add` where it is called, and `norm`.
    assert_eq!(c.hover("main.aja", 14, 13), "fn add(a: int, b: int) -> int");
    assert_eq!(c.hover("main.aja", 14, 19), "fn norm(self) -> int");
    // A field.
    assert_eq!(c.hover("main.aja", 4, 13), "x: int");
    // A type's name.
    assert_eq!(c.hover("main.aja", 13, 13), "struct Point");
    // An expression with no name: `a + b` at the `+`.
    assert_eq!(c.hover("main.aja", 9, 6), "int");
}

#[test]
fn hover_works_despite_type_errors() {
    let mut c = Client::new("hover-errors", &[]);
    c.open(
        "main.aja",
        "fn main() {\n    let xs = [1, 2];\n    let y: str = 1;\n}\n",
    );
    assert_eq!(c.diagnostics("main.aja").len(), 1);
    assert_eq!(c.hover("main.aja", 1, 8), "xs: List<int>");
}

#[test]
fn goes_to_definitions_and_finds_references() {
    let mut c = Client::new("definition", &[]);
    c.open("main.aja", MAIN);
    c.diagnostics("main.aja");
    let def = |c: &mut Client, line, ch| {
        let d = c.at("textDocument/definition", "main.aja", line, ch);
        start(&d["range"])
    };
    // `add` → its definition, `p` → its `let`, `norm` → its method,
    // `x` in `self.x` → its field, `Point` → the struct.
    assert_eq!(def(&mut c, 14, 13), (8, 3));
    assert_eq!(def(&mut c, 14, 17), (13, 8));
    assert_eq!(def(&mut c, 14, 20), (3, 7));
    assert_eq!(def(&mut c, 4, 13), (0, 15));
    assert_eq!(def(&mut c, 13, 13), (0, 7));

    // `a`'s uses: its parameter and `a + b`.
    let refs = c.at("textDocument/references", "main.aja", 8, 7);
    let refs: Vec<_> = refs
        .as_array()
        .unwrap()
        .iter()
        .map(|l| start(&l["range"]))
        .collect();
    assert_eq!(refs, vec![(8, 7), (9, 4)]);
}

#[test]
fn goes_to_the_standard_library() {
    let mut c = Client::new("std", &[]);
    c.open(
        "main.aja",
        "import std::io;\n\nfn main() {\n    let out = io::stdout();\n}\n",
    );
    assert_eq!(c.diagnostics("main.aja"), Vec::<Value>::new());
    let d = c.at("textDocument/definition", "main.aja", 3, 19);
    let uri = d["uri"].as_str().unwrap();
    assert!(uri.ends_with("/std/io.aja"), "{uri}");
    let path = Url::parse(uri).unwrap().to_file_path().unwrap();
    let text = std::fs::read_to_string(path).unwrap();
    let line = start(&d["range"]).0 as usize;
    assert!(text.lines().nth(line).unwrap().contains("fn stdout"));
}

#[test]
fn completes_fields_and_methods() {
    let mut c = Client::new("complete", &[]);
    let text = MAIN.replace("    print(n);\n", "    p.\n    print(n);\n");
    c.open("main.aja", &text);
    c.diagnostics("main.aja");
    let labels = |v: Value| -> Vec<String> {
        v.as_array()
            .unwrap()
            .iter()
            .map(|i| i["label"].as_str().unwrap().to_string())
            .collect()
    };
    let items = c.at("textDocument/completion", "main.aja", 15, 6);
    assert_eq!(labels(items), ["x", "y", "norm"].map(String::from));

    // With part of the name written, and on a str, with the prelude's
    // methods.
    let text = MAIN.replace("    print(n);\n", "    let s = \"hi\";\n    s.le\n");
    c.change("main.aja", &text);
    c.diagnostics("main.aja");
    let items = labels(c.at("textDocument/completion", "main.aja", 16, 8));
    assert!(items.contains(&"len".to_string()), "{items:?}");

    // Not after a `.`.
    assert_eq!(
        c.at("textDocument/completion", "main.aja", 15, 8),
        Value::Null
    );
}

#[test]
fn checks_a_module_from_its_programs_root_with_unsaved_imports() {
    let shapes = "pub fn area(w: int, h: int) -> int {\n    w * h\n}\n";
    let mut c = Client::new(
        "modules",
        &[
            ("main.aja", "import geo::rect;\n\nfn main() {\n    print(rect::double(2));\n}\n"),
            ("geo/shapes.aja", shapes),
            (
                "geo/rect.aja",
                "import geo::shapes;\n\npub fn double(x: int) -> int {\n    shapes::area(x, 2)\n}\n",
            ),
        ],
    );
    let rect = std::fs::read_to_string(c.dir.join("geo/rect.aja")).unwrap();
    c.open("geo/rect.aja", &rect);
    assert_eq!(c.diagnostics("geo/rect.aja"), Vec::<Value>::new());
    let d = c.at("textDocument/definition", "geo/rect.aja", 3, 13);
    assert!(d["uri"].as_str().unwrap().ends_with("geo/shapes.aja"));

    // An unsaved change to an open module is what the files importing it
    // see.
    c.open("geo/shapes.aja", shapes);
    c.diagnostics("geo/shapes.aja");
    // Opening it checks the files that import it again.
    assert_eq!(c.diagnostics("geo/rect.aja"), Vec::<Value>::new());
    c.change("geo/shapes.aja", &shapes.replace("h: int", "h: str"));
    c.diagnostics("geo/shapes.aja");
    let ds = c.diagnostics("geo/rect.aja");
    assert_eq!(ds.len(), 1, "{ds:?}");
    assert!(ds[0]["message"].as_str().unwrap().contains("expects str"));
}

#[test]
fn outlines_a_file() {
    let mut c = Client::new("outline", &[]);
    let text = format!("{MAIN}\ntest \"adds\" {{\n    print(add(1, 2));\n}}\n");
    c.open("main.aja", &text);
    c.diagnostics("main.aja");
    let symbols = c.request(
        "textDocument/documentSymbol",
        json!({ "textDocument": { "uri": c.uri("main.aja") } }),
    );
    let names: Vec<&str> = symbols
        .as_array()
        .unwrap()
        .iter()
        .map(|s| s["name"].as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        ["Point", "impl Point", "add", "main", "test \"adds\""]
    );
    assert_eq!(symbols[1]["children"][0]["name"], "norm");
}

#[test]
fn completes_the_pub_items_of_imported_modules() {
    let shapes = "\
pub struct Rect { pub w: int, pub h: int }
pub enum Shape { Circle(float), Square(float) }
pub fn area(r: Rect) -> int { r.w * r.h }
fn helper() -> int { 1 }
";
    let mut c = Client::new("complete-modules", &[("geo/shapes.aja", shapes)]);
    let main = "\
import std::io;
import geo::shapes;

fn main() {
    let out = io::
    shapes::ar
}
";
    c.open("main.aja", main);
    c.diagnostics("main.aja");
    let items = |v: Value| -> Vec<(String, String)> {
        v.as_array()
            .unwrap()
            .iter()
            .map(|i| {
                let label = i["label"].as_str().unwrap().to_string();
                (label, i["detail"].as_str().unwrap_or_default().to_string())
            })
            .collect()
    };

    // The standard library's `io`, after `io::` with nothing written yet.
    let io = items(c.at("textDocument/completion", "main.aja", 4, 18));
    let names: Vec<&str> = io.iter().map(|(n, _)| n.as_str()).collect();
    assert_eq!(
        names,
        [
            "Error",
            "ErrorKind",
            "Reader",
            "Writer",
            "stderr",
            "stdin",
            "stdout"
        ]
    );
    let stdout = io.iter().find(|(n, _)| n == "stdout").unwrap();
    assert_eq!(stdout.1, "fn stdout() -> std::io::Writer");

    // A module of the program's, with part of a name written: its `pub`
    // items, not `helper`, with what each is.
    let geo = items(c.at("textDocument/completion", "main.aja", 5, 14));
    assert_eq!(
        geo,
        [
            ("Rect", "struct Rect"),
            ("Shape", "enum Shape"),
            ("area", "fn area(r: geo::shapes::Rect) -> int"),
        ]
        .map(|(n, d)| (n.to_string(), d.to_string()))
    );

    // Nothing for a name that isn't an imported module, or for a path
    // that goes on past a module (`shapes::Shape::` names a type's).
    let text = "import geo::shapes;\n\nfn main() {\n    nope::\n    shapes::Shape::\n}\n";
    c.change("main.aja", text);
    c.diagnostics("main.aja");
    assert_eq!(
        c.at("textDocument/completion", "main.aja", 3, 10),
        Value::Null
    );
    assert_eq!(
        c.at("textDocument/completion", "main.aja", 4, 19),
        Value::Null
    );
}

/// The labels and details of a completion response.
fn completion_items(v: &Value) -> Vec<(String, String)> {
    v.as_array()
        .unwrap_or_else(|| panic!("no completions: {v}"))
        .iter()
        .map(|i| {
            let label = i["label"].as_str().unwrap().to_string();
            (label, i["detail"].as_str().unwrap_or_default().to_string())
        })
        .collect()
}

fn labels(v: &Value) -> Vec<String> {
    completion_items(v).into_iter().map(|(l, _)| l).collect()
}

#[test]
fn completes_variants_and_associated_functions_after_a_type() {
    let shapes = "\
pub enum Shape { Circle(float), Square(float), Empty }

impl Shape {
    pub fn unit() -> Shape { Shape::Square(1.0) }
    pub fn area(self) -> float { 0.0 }
    fn secret() -> int { 1 }
}
";
    let mut c = Client::new("complete-types", &[("geo/shapes.aja", shapes)]);
    let header = "import geo::shapes;\nimport geo::shapes::{Shape};\n\nfn main() {\n";
    let mut complete = |line: &str| {
        let text = format!("{header}    let a = {line}\n}}\n");
        c.open("main.aja", &text);
        c.diagnostics("main.aja");
        let at = "    let a = ".len() + line.len();
        c.at("textDocument/completion", "main.aja", 4, at as u32)
    };

    // Variants in the order they're declared, then the `pub` associated
    // functions: not the method `area`, nor the private `secret`.
    let items = completion_items(&complete("Shape::"));
    assert_eq!(
        items,
        [
            ("Circle", "Circle(float)"),
            ("Square", "Square(float)"),
            ("Empty", "Empty"),
            ("unit", "fn unit() -> geo::shapes::Shape"),
        ]
        .map(|(l, d)| (l.to_string(), d.to_string()))
    );
    // Through the module, with part of the name written.
    let through = labels(&complete("shapes::Shape::Ci"));
    assert_eq!(through, ["Circle", "Square", "Empty", "unit"]);
    // The prelude's types too.
    let option = labels(&complete("Option::"));
    assert!(
        option.starts_with(&["None".into(), "Some".into()]),
        "{option:?}"
    );
}

#[test]
fn completes_modules_and_items_in_imports() {
    let shapes = "\
pub struct Rect { pub w: int }
pub enum Shape { Circle(float) }
pub fn area<T: Hash>(r: Rect, tag: T) -> int { r.w }
fn helper() -> int { 1 }
";
    let mut c = Client::new(
        "complete-imports",
        &[
            ("geo/shapes.aja", shapes),
            ("geo/util.aja", "pub fn twice(x: int) -> int { x * 2 }\n"),
            ("geo/deep/inner.aja", ""),
            ("geo/notes.txt", ""),
            ("assets/logo.png", ""),
            ("geo.aja", "pub fn origin() -> int { 0 }\n"),
        ],
    );
    c.open("main.aja", "import \n\nfn main() {}\n");
    c.diagnostics("main.aja");
    let complete = |c: &mut Client, text: &str| {
        c.change("main.aja", &format!("{text}\n\nfn main() {{}}\n"));
        c.diagnostics("main.aja");
        let at = text.chars().count() as u32;
        c.at("textDocument/completion", "main.aja", 0, at)
    };

    // At the root: the standard library, and the modules and directories
    // there (not `assets`, which has no Aja files, nor this file).
    let top = completion_items(&complete(&mut c, "import "));
    assert_eq!(
        top,
        [("std", "the standard library"), ("geo", "module")]
            .map(|(l, d)| (l.to_string(), d.to_string()))
    );

    // In a directory, also the items of the module of the same name.
    let geo = labels(&complete(&mut c, "import geo::"));
    assert_eq!(geo, ["deep", "shapes", "util", "origin"]);

    let std = labels(&complete(&mut c, "import std::i"));
    assert!(
        std.contains(&"io".into()) && std.contains(&"collections".into()),
        "{std:?}"
    );
    assert!(!std.contains(&"native".into()));

    // An item by path, or in braces, without those already listed.
    let items = completion_items(&complete(&mut c, "import geo::shapes::"));
    assert_eq!(
        items,
        [
            ("Rect", "struct Rect"),
            ("Shape", "enum Shape"),
            ("area", "fn area<T: Hash>(r: Rect, tag: T) -> int"),
        ]
        .map(|(l, d)| (l.to_string(), d.to_string()))
    );
    let braces = labels(&complete(&mut c, "import geo::shapes::{Rect, "));
    assert_eq!(braces, ["Shape", "area"]);
    let std_items = labels(&complete(&mut c, "import std::io::{"));
    assert!(std_items.contains(&"stdout".into()), "{std_items:?}");
}
