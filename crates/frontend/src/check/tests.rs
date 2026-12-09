use super::*;
use crate::{lexer::tokenize, parse::Parser};

fn check(src: &str) -> Result<(), Vec<TypeError>> {
    let ast = Parser::new(tokenize(src).unwrap().into_iter())
        .parse()
        .unwrap();
    check_program(&ast).map(|_| ())
}

#[track_caller]
fn ok(src: &str) {
    if let Err(errors) = check(src) {
        let msgs: Vec<&str> = errors.iter().map(|e| e.message.as_str()).collect();
        panic!("expected no type errors, got {msgs:#?}");
    }
}

/// The single error a program has: its message, and the source text it points at.
#[track_caller]
fn error(src: &str) -> (String, String) {
    let errors = check(src).expect_err("program should have a type error");
    assert_eq!(errors.len(), 1, "expected one error, got {errors:#?}");
    let e = &errors[0];
    let line = src.lines().nth(e.span.start.line as usize - 1).unwrap();
    let text = line
        .chars()
        .skip(e.span.start.col as usize - 1)
        .take((e.span.end.col - e.span.start.col) as usize)
        .collect();
    (e.message.clone(), text)
}

#[track_caller]
fn help(src: &str) -> String {
    check(src).unwrap_err()[0]
        .help
        .clone()
        .expect("error should have help")
}

#[test]
fn well_typed_programs_pass() {
    ok(
        "fn fib(n: int) -> int { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }
        fn main() -> int { fib(10) }",
    );
    ok("fn main() { let x = 1; var y = x * 2; assert(y == 2); print(\"y =\", y, \"\\n\"); }");
    ok("fn main() -> bool { let a = true; a && !false || 1.5 < 2.0 }");
    ok("fn main() -> str { var s = \"a\"; s = \"b\"; s }");
}

#[test]
fn functions_can_be_used_before_they_are_defined() {
    ok("fn main() -> bool { is_even(10) }
        fn is_even(n: int) -> bool { if n == 0 { true } else { is_odd(n - 1) } }
        fn is_odd(n: int) -> bool { if n == 0 { false } else { is_even(n - 1) } }");
}

#[test]
fn closure_types_are_inferred_from_use() {
    // `x` is inferred from the `+`, the closure's return type from its body.
    ok("fn main() -> int { let inc = fn(x) { x + 1 }; inc(41) }");
    // Parameters of a higher-order closure are inferred from how they're used.
    ok("fn main() -> int { let twice = fn(f, x) { f(f(x)) }; twice(fn(y) { y * 2 }, 3) }");
    // A parameter's type can come from a later call.
    ok("fn main() -> float { let add = fn(a, b) { a + b }; add(1.5, 2.0) }");
    // Closures capture and mutate their environment.
    ok(
        "fn counter() -> (int) -> int { var c = 0; fn(x) { c = c + x; c } }
        fn main() -> int { let k = counter(); k(1); k(5) }",
    );
}

#[test]
fn closures_are_not_polymorphic() {
    // No let-generalization: `id` gets one type, fixed by its first use.
    let (msg, at) = error("fn main() { let id = fn(x) { x }; id(1); id(true); }");
    assert_eq!(
        msg,
        "mismatched types: argument 1 of function 'id' expects int, found bool"
    );
    assert_eq!(at, "true");
}

#[test]
fn function_types_in_signatures() {
    ok("fn apply(f: (int) -> int, x: int) -> int { f(x) }
        fn main() -> int { apply(fn(n) { n * 3 }, 2) }");
    let (msg, at) = error(
        "fn apply(f: (int) -> int, x: int) -> int { f(x) }
fn main() -> int { apply(fn(s: str) { 1 }, 2) }",
    );
    assert_eq!(
        msg,
        "mismatched types: parameter 'f' of function 'apply' expects (int) -> int, found (str) -> int"
    );
    assert_eq!(at, "fn(s: str) { 1 }");
}

#[test]
fn signatures_must_be_annotated() {
    let (msg, at) = error("fn double(n) -> int { n * 2 } fn main() -> int { double(2) }");
    assert_eq!(
        msg,
        "parameter 'n' of function 'double' needs a type annotation"
    );
    assert_eq!(at, "n");
    // The suggestion uses what the body reveals.
    assert_eq!(
        help("fn neg(b) -> bool { !b } fn main() -> bool { neg(true) }"),
        "add a type: `b: bool`"
    );
}

#[test]
fn missing_return_type_means_void() {
    ok("fn log(s: str) { print(s); } fn main() { log(\"x\") }");
    let (msg, at) = error("fn one() { 1 } fn main() { one(); }");
    assert_eq!(
        msg,
        "mismatched types: function 'one' has no return type, so it returns void, but this is int"
    );
    assert_eq!(at, "1");
    assert_eq!(
        help("fn one() { 1 } fn main() { one(); }"),
        "add a return type after the parameters: `-> int`"
    );
}

#[test]
fn return_statements() {
    ok("fn f(n: int) -> int { if n == 0 { return 1; } n * f(n - 1) } fn main() -> int { f(3) }");
    // Both branches return, so the `if` itself never produces a value.
    ok("fn f(b: bool) -> int { if b { return 1; } else { return 2; } } fn main() -> int { f(true) }");
    ok("fn f(b: bool) -> int { let x = if b { return 0; } else { 5 }; x } fn main() -> int { f(true) }");
    let (msg, at) = error("fn f() -> int { return \"no\"; } fn main() -> int { f() }");
    assert_eq!(
        msg,
        "mismatched types: function 'f' is declared to return int, but this is str"
    );
    assert_eq!(at, "\"no\"");
    // A path that falls off the end of the body produces void.
    let (msg, _) =
        error("fn f(b: bool) -> int { if b { return 1; } } fn main() -> int { f(true) }");
    assert_eq!(
        msg,
        "mismatched types: function 'f' is declared to return int, but this is void"
    );
}

#[test]
fn closure_return_types_must_agree() {
    let (msg, at) =
        error("fn main() { let f = fn(b: bool) { if b { return 1; } \"s\" }; f(true); }");
    assert_eq!(
        msg,
        "mismatched types: this closure returns int elsewhere, but this is str"
    );
    assert_eq!(at, "\"s\"");
}

#[test]
fn operator_errors() {
    let (msg, at) = error("fn main() { let a = 1; a + \"s\"; }");
    assert_eq!(msg, "cannot apply '+' to int and str");
    assert_eq!(at, "a + \"s\"");
    let errors = check("fn main() { 1 + 2.0; }").unwrap_err();
    assert_eq!(
        errors[0].notes,
        vec!["int and float are not converted automatically"]
    );
    // Lists of floats aren't Ord, though floats can be compared.
    assert_eq!(
        error("fn main() { [1.5] < [2.5]; }").0,
        "cannot apply '<' to List<float> and List<float>"
    );
    assert_eq!(
        error("fn main() { -true; }").0,
        "cannot apply '-' to bool; it expects an int or float"
    );
    assert_eq!(
        error("fn main() { !1; }").0,
        "cannot apply '!' to int; it expects a bool"
    );
    let (msg, at) = error("fn main() { true && 5; }");
    assert_eq!(
        msg,
        "'&&' expects bool operands, but the right operand is int"
    );
    assert_eq!(at, "5");
    let (msg, _) = error("fn main() { let f = fn() { 1 }; f == f; }");
    assert_eq!(msg, "cannot apply '==' to () -> int and () -> int");
}

#[test]
fn numeric_operators_constrain_inferred_types() {
    // `a + b` restricts `a` to int, float, or str, so a bool doesn't fit.
    let (msg, at) = error("fn main() { let add = fn(a, b) { a + b }; add(true, false); }");
    assert_eq!(
        msg,
        "mismatched types: argument 1 of function 'add' expects {number or str}, found bool"
    );
    assert_eq!(at, "true");
    // `a - b` restricts it to int or float.
    let (msg, _) = error("fn main() { let sub = fn(a, b) { a - b }; sub(\"x\", \"y\"); }");
    assert_eq!(
        msg,
        "mismatched types: argument 1 of function 'sub' expects {number}, found str"
    );
}

#[test]
fn conditions_must_be_bool() {
    let (msg, at) = error("fn main() { if 1 { 2 } else { 3 }; }");
    assert_eq!(msg, "'if' condition must be a bool, found int");
    assert_eq!(at, "1");
    assert_eq!(
        error("fn main() { while \"x\" { } }").0,
        "'while' condition must be a bool, found str"
    );
    let (msg, at) = error("fn main() { let x = if true { 1 } else { \"one\" }; }");
    assert_eq!(msg, "'if' and 'else' have incompatible types: int and str");
    assert_eq!(at, "\"one\"");
}

#[test]
fn let_and_assignment() {
    let (msg, at) = error("fn main() { let x: str = 5; }");
    assert_eq!(
        msg,
        "mismatched types: 'x' is declared as str but was given int"
    );
    assert_eq!(at, "5");
    let (msg, at) = error("fn main() { var x = 1; x = \"s\"; }");
    assert_eq!(
        msg,
        "mismatched types: cannot assign str to 'x', which has type int"
    );
    assert_eq!(at, "\"s\"");
    // Shadowing introduces a new variable, which may have a new type.
    ok("fn main() -> str { let a: int = 1; let a: str = \"s\"; a }");
}

#[test]
fn closures_can_call_themselves() {
    // The return type is inferred through the recursive call.
    ok("fn main() -> int { let fact = fn(n: int) { if n == 0 { 1 } else { n * fact(n - 1) } }; fact(5) }");
    ok("fn main() -> int { let fib = fn(n) { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }; fib(10) }");
    ok("fn main() { let f: (int) -> int = fn(n) { f(n) }; }");
    let (msg, _) = error("fn main() { let f = fn(x) { f(true); x + 1 }; }");
    assert_eq!(
        msg,
        "mismatched types: 'f' is used as (bool) -> _ inside its own definition, but it is (int) -> int"
    );
    // Only a closure sees its own name; other values see the earlier one.
    let (msg, _) = error("fn main() { let x = x + 1; }");
    assert_eq!(msg, "cannot find variable 'x' in this scope");
}

#[test]
fn only_var_can_be_assigned() {
    ok("fn main() -> int { var x = 1; x = x + 1; x }");
    ok("fn main() -> int { var x: int = 1; let f = fn() { x = 2; }; f(); x }");
    let (msg, at) = error("fn main() { let x = 1; x = 2; }");
    assert_eq!(
        msg,
        "cannot assign to 'x' because it was declared with 'let'"
    );
    assert_eq!(at, "x = 2");
    assert_eq!(
        help("fn main() { let x = 1; x = 2; }"),
        "declare it with 'var' to make it mutable: `var x = ...;`"
    );
    // Closures can't assign to a captured `let` either.
    let (msg, _) = error("fn main() { let x = 1; let f = fn() { x = 2; }; }");
    assert_eq!(
        msg,
        "cannot assign to 'x' because it was declared with 'let'"
    );
    let (msg, at) = error("fn f(n: int) { n = 2; }");
    assert_eq!(msg, "cannot assign to 'n' because it is a parameter");
    assert_eq!(at, "n = 2");
    assert_eq!(
        help("fn f(n: int) { n = 2; }"),
        "copy it into a mutable variable first: `var n = n;`"
    );
    let (msg, _) = error("fn f(x: int) { match x { n => { n = 2; } } }");
    assert_eq!(msg, "cannot assign to 'n' because it is bound by a pattern");
    // A `var` can shadow a `let` or a parameter, and the other way round.
    ok("fn f(n: int) -> int { var n = n; n = n + 1; n }");
    let (msg, _) = error("fn main() { var x = 1; let x = x; x = 2; }");
    assert_eq!(
        msg,
        "cannot assign to 'x' because it was declared with 'let'"
    );
}

#[test]
fn calls() {
    let (msg, at) = error("fn g(x: int) -> int { x } fn main() -> int { g(1, 2) }");
    assert_eq!(msg, "function 'g' takes 1 argument but 2 were given");
    assert_eq!(at, "g(1, 2)");
    assert_eq!(
        error("fn main() { assert(); }").0,
        "function 'assert' takes 1 argument but 0 were given"
    );
    assert_eq!(
        error("fn main() { sleep(\"long\"); }").0,
        "mismatched types: parameter 'ms' of function 'sleep' expects int, found str"
    );
    let (msg, at) = error("fn main() { let x = 1; x(2); }");
    assert_eq!(
        msg,
        "cannot call a value of type int ('x' is not a function)"
    );
    assert_eq!(at, "x");
    assert_eq!(
        error("fn main() { let p = print; }").0,
        "'print' can only be called directly"
    );
    ok("fn main() { println(\"n =\", 1, true); }");
}

#[test]
fn undefined_variables_suggest_close_names() {
    let (msg, at) = error("fn main() { let count = 1; cout; }");
    assert_eq!(msg, "cannot find variable 'cout' in this scope");
    assert_eq!(at, "cout");
    assert_eq!(
        help("fn main() { let count = 1; cout; }"),
        "a variable with a similar name exists: 'count'"
    );
    // Parameters stay inside their function.
    assert_eq!(
        error("fn g(x: int) -> int { x } fn main() -> int { g(4); x }").0,
        "cannot find variable 'x' in this scope"
    );
}

#[test]
fn types_that_cannot_be_inferred_need_annotations() {
    let (msg, at) = error("fn main() { let f = fn(x) { x }; }");
    assert_eq!(
        msg,
        "type annotations needed: cannot infer the type of parameter 'x'"
    );
    assert_eq!(at, "x");
    let (msg, _) = error("fn main() { let add = fn(a: int, b) { a }; }");
    assert_eq!(
        msg,
        "type annotations needed: cannot infer the type of parameter 'b'"
    );
}

#[test]
fn one_mistake_gives_one_error() {
    // The undefined variable isn't also reported as a bad operand, argument, etc.
    let (msg, _) = error("fn f(n: int) -> int { n } fn main() -> int { f(nope + 1) * 2 }");
    assert_eq!(msg, "cannot find variable 'nope' in this scope");
}

#[test]
fn infinite_types_are_rejected() {
    let (msg, at) = error("fn main() { let f = fn(g) { g(g) }; }");
    assert_eq!(
        msg,
        "mismatched types: argument 1 of function 'g' expects _, found (_) -> _"
    );
    assert_eq!(at, "g");
    let errors = check("fn main() { let f = fn(g) { g(g) }; }").unwrap_err();
    assert!(errors[0].notes[0].contains("infinite type"));
}

#[test]
fn duplicate_and_builtin_names() {
    let (msg, at) = error("fn f() { } fn f() { } fn main() { }");
    assert_eq!(msg, "function 'f' is defined more than once");
    assert_eq!(at, "f");
    assert_eq!(
        error("fn clock() -> int { 1 } fn main() { }").0,
        "function 'clock' conflicts with the built-in function of the same name"
    );
}

#[test]
fn repl_keeps_bindings_only_from_inputs_that_check() {
    let mut c = Checker::new();
    let stmt = |src: &str| {
        Parser::new(tokenize(src).unwrap().into_iter())
            .parse_stmt_only()
            .unwrap()
    };
    assert!(c.check_repl_stmt(&stmt("let x = 1")).is_ok());
    assert!(c.check_repl_stmt(&stmt("x + 1")).is_ok());
    assert!(c.check_repl_stmt(&stmt("let y: str = x")).is_err());
    // `y` was rejected, so it isn't defined.
    let errors = c.check_repl_stmt(&stmt("y")).unwrap_err();
    assert_eq!(errors[0].message, "cannot find variable 'y' in this scope");
    assert!(c.check_repl_stmt(&stmt("return 1")).is_err());
}

// ---- Structs, enums, and match ----------------------------------------------

const SHAPES: &str = "
struct Point { x: int, y: int }
enum Shape { Circle(Point, int), Rect(Point, Point), Empty }
enum Color { Red, Green, Blue }
";

/// Check `src` with the definitions in [`SHAPES`] before it.
fn with_shapes(src: &str) -> String {
    format!("{SHAPES}{src}")
}

#[track_caller]
fn shapes_ok(src: &str) {
    ok(&with_shapes(src));
}

#[track_caller]
fn shapes_error(src: &str) -> (String, String) {
    error(&with_shapes(src))
}

#[test]
fn structs_and_enums_check() {
    shapes_ok("fn main() -> int { let p = Point { x: 1, y: 2 }; p.x + p.y }");
    shapes_ok("fn main() -> Shape { Shape::Circle(Point { y: 2, x: 1 }, 3) }");
    shapes_ok("fn main() -> Color { Color::Red }");
    shapes_ok("fn origin(p: Point) -> Point { Point { x: 0, ..p } } fn main() { }");
    // Field shorthand.
    shapes_ok("fn main() -> Point { let x = 1; let y = 2; Point { x, y } }");
    // Types can refer to each other and to themselves, in any order.
    ok("enum Seq { Nil, Cons(Item, Seq) } struct Item { n: int } fn main() { }");
    // Inferred from use.
    shapes_ok("fn main() -> int { let f = fn(c) { match c { Color::Red => 1, _ => 2 } }; f(Color::Blue) }");
}

#[test]
fn struct_and_enum_equality() {
    shapes_ok("fn main() -> bool { (Point { x: 1, y: 2 } == Point { x: 1, y: 2 }) && (Color::Red != Color::Blue) }");
    let (msg, _) =
        error("struct F { f: () -> void } fn main() -> bool { let a = F { f: fn() { } }; a == a }");
    assert_eq!(msg, "cannot apply '==' to F and F");
    // Comparable types can contain themselves.
    ok("enum L { Nil, Cons(int, L) } fn main() -> bool { L::Nil == L::Cons(1, L::Nil) }");
}

#[test]
fn unknown_types_and_names() {
    let (msg, at) = error("fn f(p: Pont) { } struct Point { x: int } fn main() { }");
    assert_eq!(msg, "cannot find type 'Pont'");
    assert_eq!(at, "Pont");
    assert_eq!(
        help("fn f(p: Pont) { } struct Point { x: int } fn main() { }"),
        "a type with a similar name exists: 'Point'"
    );
    let (msg, at) = shapes_error("fn main() { let p = Pointt { x: 1, y: 2 }; }");
    assert_eq!(msg, "cannot find struct 'Pointt'");
    assert_eq!(at, "Pointt");
    assert_eq!(
        shapes_error("fn main() { Shape { x: 1 }; }").0,
        "'Shape' is an enum, not a struct"
    );
    assert_eq!(
        shapes_error("fn main() { Point::Origin; }").0,
        "'Point' is a struct, not an enum"
    );
    let (msg, at) = shapes_error("fn main() { Shape::Square; }");
    assert_eq!(msg, "enum 'Shape' has no variant 'Square'");
    assert_eq!(at, "Shape::Square");
    assert_eq!(
        help(&with_shapes("fn main() { Color::Gren; }")),
        "a variant with a similar name exists: 'Color::Green'"
    );
    assert_eq!(
        help(&with_shapes("fn main() { let p = Point; }")),
        "'Point' is a struct; make one with `Point { ... }`"
    );
}

#[test]
fn bad_definitions() {
    assert_eq!(
        error("struct A { } enum A { } fn main() { }").0,
        "type 'A' is defined more than once"
    );
    assert_eq!(
        error("struct int { } fn main() { }").0,
        "'int' is a built-in type, so it can't be redefined"
    );
    assert_eq!(
        error("struct P { x: int, x: int } fn main() { }").0,
        "struct 'P' has more than one field named 'x'"
    );
    assert_eq!(
        error("enum E { A, A } fn main() { }").0,
        "enum 'E' has more than one variant named 'A'"
    );
    assert_eq!(
        error("struct P { q: Q } fn main() { }").0,
        "cannot find type 'Q'"
    );
}

#[test]
fn struct_literal_errors() {
    let (msg, at) = shapes_error("fn main() { Point { x: 1 }; }");
    assert_eq!(msg, "missing field 'y' in 'Point'");
    assert_eq!(at, "Point");
    assert_eq!(
        shapes_error("fn main() { Point { }; }").0,
        "missing fields 'x' and 'y' in 'Point'"
    );
    let (msg, at) = shapes_error("fn main() { Point { x: 1, y: 2, z: 3 }; }");
    assert_eq!(msg, "struct 'Point' has no field 'z'");
    assert_eq!(at, "z");
    assert_eq!(
        shapes_error("fn main() { Point { x: 1, x: 2, y: 3 }; }").0,
        "field 'x' is given more than once"
    );
    let (msg, at) = shapes_error("fn main() { Point { x: 1, y: true }; }");
    assert_eq!(
        msg,
        "mismatched types: field 'y' of 'Point' is int, but was given bool"
    );
    assert_eq!(at, "true");
    assert_eq!(
        shapes_error("fn main() { Point { x: 1, ..Color::Red }; }").0,
        "mismatched types: the value after '..' must be a Point, found Color"
    );
}

#[test]
fn field_access_errors() {
    let (msg, at) = shapes_error("fn main() -> int { let p = Point { x: 1, y: 2 }; p.z }");
    assert_eq!(msg, "struct 'Point' has no field 'z'");
    assert_eq!(at, "z");
    assert_eq!(
        shapes_error("fn main() { let s = Shape::Empty; s.x; }").0,
        "'Shape' is an enum, so it has no fields"
    );
    assert_eq!(
        shapes_error("fn main() { let n = 1; n.x; }").0,
        "int has no field 'x'"
    );
    let (msg, at) = shapes_error("fn main() { let f = fn(p) { p.x }; }");
    assert!(msg.starts_with("type annotations needed"), "{msg}");
    assert_eq!(at, "p");
    // Annotating the parameter fixes it.
    shapes_ok("fn main() -> int { let f = fn(p: Point) { p.x }; f(Point { x: 1, y: 2 }) }");
}

#[test]
fn variant_construction_errors() {
    let (msg, at) = shapes_error("fn main() { Shape::Circle; }");
    assert_eq!(
        msg,
        "variant 'Shape::Circle' holds 2 values, so it must be given them"
    );
    assert_eq!(at, "Shape::Circle");
    assert_eq!(
        shapes_error("fn main() { Shape::Empty(); }").0,
        "variant 'Shape::Empty' holds no values, so it can't be called"
    );
    assert_eq!(
        shapes_error("fn main() { Shape::Circle(Point { x: 1, y: 2 }); }").0,
        "variant 'Shape::Circle' holds 2 values but 1 was given"
    );
    let (msg, at) = shapes_error("fn main() { Shape::Circle(Point { x: 1, y: 2 }, 1.5); }");
    assert_eq!(
        msg,
        "mismatched types: value 2 of 'Shape::Circle' is int, found float"
    );
    assert_eq!(at, "1.5");
}

#[test]
fn match_types() {
    shapes_ok(
        "fn area(s: Shape) -> int {
            match s {
                Shape::Circle(_, r) => 3 * r * r,
                Shape::Rect(a, b) => (b.x - a.x) * (b.y - a.y),
                Shape::Empty => 0,
            }
        }
        fn main() { }",
    );
    // Arms that return don't need to agree with the others.
    shapes_ok("fn f(c: Color) -> int { let n = match c { Color::Red => { return 0; }, _ => 1 }; n } fn main() { }");
    // A match can be a statement.
    shapes_ok("fn main() { match Color::Red { Color::Red => println(1), _ => { } } }");
    let (msg, at) = shapes_error(
        "fn f(c: Color) -> int { match c { Color::Red => 1, _ => true } } fn main() { }",
    );
    assert_eq!(msg, "match arms have incompatible types: int and bool");
    assert_eq!(at, "true");
    let (msg, at) =
        shapes_error("fn f(c: Color) -> int { match c { 1 => 1, _ => 2 } } fn main() { }");
    assert_eq!(
        msg,
        "mismatched types: this pattern matches int, but the value is Color"
    );
    assert_eq!(at, "1");
    let (msg, _) = shapes_error(
        "fn f(c: Color) -> int { match c { Color::Red if 1 => 1, _ => 2 } } fn main() { }",
    );
    assert_eq!(msg, "a match guard must be a bool, found int");
}

#[test]
fn pattern_errors() {
    let (msg, at) =
        shapes_error("fn f(c: Color) -> int { match c { Red => 1, _ => 2 } } fn main() { }");
    assert_eq!(
        msg,
        "this pattern binds a new variable 'Red', which matches anything"
    );
    assert_eq!(at, "Red");
    assert_eq!(
        help(&with_shapes(
            "fn f(c: Color) -> int { match c { Red => 1, _ => 2 } } fn main() { }"
        )),
        "to match the variant, write `Color::Red`"
    );
    assert_eq!(
        shapes_error(
            "fn f(s: Shape) -> int { match s { Shape::Circle => 1, _ => 2 } } fn main() { }"
        )
        .0,
        "variant 'Shape::Circle' holds 2 values"
    );
    assert_eq!(
        shapes_error(
            "fn f(s: Shape) -> int { match s { Shape::Circle(p) => 1, _ => 2 } } fn main() { }"
        )
        .0,
        "this pattern has 1 field but variant 'Shape::Circle' holds 2 values"
    );
    assert_eq!(
        shapes_error("fn f(p: Point) -> int { match p { Point { x } => x } } fn main() { }").0,
        "pattern does not mention field 'y'"
    );
    shapes_ok("fn f(p: Point) -> int { match p { Point { x, .. } => x } } fn main() { }");
    assert_eq!(
        shapes_error(
            "fn f(p: Point) -> int { match p { Point { x: a, y: a } => a } } fn main() { }"
        )
        .0,
        "'a' is bound more than once in this pattern"
    );
}

#[test]
fn match_must_be_exhaustive() {
    let (msg, at) = shapes_error(
        "fn f(c: Color) -> int { match c { Color::Red => 1, Color::Green => 2 } } fn main() { }",
    );
    assert_eq!(msg, "non-exhaustive match: `Color::Blue` not covered");
    assert_eq!(at, "c");
    assert_eq!(
        help(&with_shapes("fn f(c: Color) -> int { match c { Color::Red => 1, Color::Green => 2 } } fn main() { }")),
        "add an arm for it: `Color::Blue => ...`"
    );
    assert_eq!(
        shapes_error("fn f(c: Color) -> int { match c { Color::Red => 1 } } fn main() { }").0,
        "non-exhaustive match: `Color::Green` and `Color::Blue` not covered"
    );
    assert_eq!(
        shapes_error("fn f(s: Shape) -> int { match s { Shape::Empty => 1 } } fn main() { }").0,
        "non-exhaustive match: `Shape::Circle(_, _)` and `Shape::Rect(_, _)` not covered"
    );
    assert_eq!(
        shapes_error("fn f(n: int) -> int { match n { 0 => 1 } } fn main() { }").0,
        "non-exhaustive match: `_` not covered"
    );
    assert_eq!(
        shapes_error("fn f(b: bool) -> int { match b { true => 1 } } fn main() { }").0,
        "non-exhaustive match: `false` not covered"
    );
    // Nested patterns.
    assert_eq!(
        error("enum L { Nil, Cons(int, L) } fn f(l: L) -> int { match l { L::Nil => 0, L::Cons(n, L::Nil) => n } } fn main() { }").0,
        "non-exhaustive match: `L::Cons(_, L::Cons(_, _))` not covered"
    );
    assert_eq!(
        shapes_error("fn f(p: Point) -> int { match p { Point { x: 0, y } => y } } fn main() { }")
            .0,
        "non-exhaustive match: `Point { .. }` not covered"
    );
    // A guarded arm doesn't count.
    let src = with_shapes("fn f(c: Color) -> int { match c { Color::Red => 1, Color::Green => 2, Color::Blue if true => 3 } } fn main() { }");
    let errors = check(&src).unwrap_err();
    assert_eq!(
        errors[0].message,
        "non-exhaustive match: `Color::Blue` not covered"
    );
    assert!(errors[0].notes.iter().any(|n| n.contains("guard")));
    // Many missing cases are summarized.
    assert_eq!(
        error("enum E { A, B, C, D, E } fn f(e: E) -> int { match e { E::A => 1 } } fn main() { }")
            .0,
        "non-exhaustive match: `E::B`, `E::C`, `E::D` and more not covered"
    );
    // An enum with no variants needs no arms.
    ok("enum Never { } fn f(n: Never) -> int { match n { } } fn main() { }");
}

#[test]
fn unreachable_arms_are_errors() {
    let (msg, at) =
        shapes_error("fn f(c: Color) -> int { match c { _ => 1, Color::Red => 2 } } fn main() { }");
    assert_eq!(msg, "unreachable pattern");
    assert_eq!(at, "Color::Red");
    assert_eq!(
        shapes_error("fn f(n: int) -> int { match n { 1 => 1, 1 => 2, _ => 3 } } fn main() { }").0,
        "unreachable pattern"
    );
    assert_eq!(
        shapes_error(
            "fn f(b: bool) -> int { match b { true => 1, false => 2, _ => 3 } } fn main() { }"
        )
        .0,
        "unreachable pattern"
    );
    // A guarded arm doesn't make later arms unreachable.
    shapes_ok("fn f(c: Color) -> int { match c { _ if false => 1, Color::Red => 2, _ => 3 } } fn main() { }");
}

#[test]
fn plus_concatenates_strings() {
    ok("fn main() -> str { \"a\" + \"b\" }");
    ok("fn main() -> str { let f = fn(a, b) { a + b }; f(\"x\", \"y\") }");
    assert_eq!(
        error("fn main() { \"a\" + 1; }").0,
        "cannot apply '+' to str and int"
    );
    assert_eq!(
        error("fn main() { \"a\" - \"b\"; }").0,
        "cannot apply '-' to str and str"
    );
    // Strings are Ord, so they can be compared.
    ok("fn main() -> bool { \"a\" < \"b\" }");
}

// ---- Generics ------------------------------------------------------------------

const GENERIC_TYPES: &str = "
struct Pair<A, B> { first: A, second: B }
enum Seq<T> { Nil, Cons(T, Seq<T>) }
";

fn generic(src: &str) -> String {
    format!("{GENERIC_TYPES}{src}")
}

#[track_caller]
fn generic_ok(src: &str) {
    ok(&generic(src));
}

/// The single error, as for [`error`]; the types are on lines 2 and 3, so
/// `src` starts on line 4.
#[track_caller]
fn generic_error(src: &str) -> (String, String) {
    error(&generic(src))
}

#[track_caller]
fn generic_note(src: &str) -> String {
    let errors = check(&generic(src)).unwrap_err();
    assert_eq!(errors.len(), 1, "expected one error, got {errors:#?}");
    errors[0].notes.join("\n")
}

#[test]
fn generic_functions_work_at_every_type() {
    ok("fn id<T>(x: T) -> T { x }
        fn main() { let a: int = id(1); let b: str = id(\"s\"); let c: bool = id(true); }");
    // Each use of a generic function gets its own type, even as a value.
    ok("fn id<T>(x: T) -> T { x }
        fn main() { let f = id; let g = id; f(1); g(\"s\"); }");
    // Type parameters can be used in annotations inside the body.
    ok("fn keep<T>(x: T) -> T { let y: T = x; y }
        fn main() { }");
    // Generic functions can call themselves and each other.
    ok(
        "fn pass<T>(x: T, n: int) -> T { if n == 0 { x } else { pass(x, n - 1) } }
        fn both<A, B>(a: A, b: B) -> A { pass(b, 1); pass(a, 2) }
        fn main() -> int { both(1, \"b\") }",
    );
    // Higher-order generic functions infer closure parameter types.
    ok("fn apply<T, U>(x: T, f: (T) -> U) -> U { f(x) }
        fn main() -> str { apply(2, fn(n) { if n > 1 { \"big\" } else { \"small\" } }) }");
}

#[test]
fn generic_types_check() {
    generic_ok(
        "fn main() {
                    let a: Option<int> = Some(1);
                    let b: Option<str> = None;
                    let p = Pair { first: 1, second: \"one\" };
                    let n: int = p.first;
                    let s: str = p.second;
                    let xs: Seq<int> = Seq::Cons(1, Seq::Cons(2, Seq::Nil));
                }",
    );
    generic_ok(
        "fn swap<A, B>(p: Pair<A, B>) -> Pair<B, A> { Pair { first: p.second, second: p.first } }
                fn main() -> str { swap(Pair { first: 1, second: \"x\" }).first }",
    );
    generic_ok(
        "fn map<T, U>(xs: Seq<T>, f: (T) -> U) -> Seq<U> {
                    match xs {
                        Seq::Nil => Seq::Nil,
                        Seq::Cons(x, rest) => Seq::Cons(f(x), map(rest, f)),
                    }
                }
                fn main() -> Seq<bool> { map(Seq::Cons(1, Seq::Nil), fn(n) { n > 0 }) }",
    );
    // The expected type decides a type argument nothing else does.
    generic_ok(
        "fn none<T>() -> Option<T> { None }
                fn main() { let o: Option<str> = none(); }",
    );
}

#[test]
fn type_arguments_must_match() {
    let (msg, at) = generic_error("fn main() { let a: Option<int> = Some(\"s\"); }");
    assert_eq!(
        msg,
        "mismatched types: 'a' is declared as Option<int> but was given Option<str>"
    );
    assert_eq!(at, "Some(\"s\")");
    assert_eq!(
        generic_error("fn f(o: Option<int>) { } fn main() { f(Some(true)); }").0,
        "mismatched types: parameter 'o' of function 'f' expects Option<int>, found Option<bool>"
    );
    assert_eq!(
        generic_error("fn main() { let xs = Seq::Cons(1, Seq::Cons(\"two\", Seq::Nil)); }").0,
        // The outer `Cons` holds an int, so its list must be a `Seq<int>`.
        "mismatched types: value 2 of 'Seq::Cons' is Seq<int>, found Seq<str>"
    );
    assert_eq!(
        generic_error("fn main() -> str { let p = Pair { first: 1, second: 2 }; p.first }").0,
        "mismatched types: function 'main' is declared to return str, but this is int"
    );
}

#[test]
fn type_argument_counts() {
    let errors = check(&generic("fn f(o: Option) { } fn main() { }")).unwrap_err();
    assert_eq!(
        errors[0].message,
        "type 'Option' takes 1 type argument but 0 were given"
    );
    assert_eq!(errors[0].help.as_deref(), Some("write `Option<int>`"));
    assert_eq!(errors[0].notes, vec!["'Option' is declared as `Option<T>`"]);
    let errors = check(&generic("fn f(p: Pair<str>) { } fn main() { }")).unwrap_err();
    assert_eq!(
        errors[0].message,
        "type 'Pair' takes 2 type arguments but 1 was given"
    );
    assert_eq!(errors[0].help.as_deref(), Some("write `Pair<str, int>`"));
    assert_eq!(
        error("struct P { x: int } fn f(p: P<int>) { } fn main() { }").0,
        "type 'P' takes no type arguments"
    );
    assert_eq!(
        error("fn f<T>(x: T<int>) { } fn main() { }").0,
        "type parameter 'T' takes no type arguments"
    );
}

#[test]
fn generic_bodies_work_for_every_type() {
    let (msg, at) = error("fn id<T>(x: T) -> T { 1 } fn main() { }");
    assert_eq!(
        msg,
        "mismatched types: function 'id' is declared to return T, but this is int"
    );
    assert_eq!(at, "1");
    assert_eq!(
        check("fn id<T>(x: T) -> T { 1 } fn main() { }").unwrap_err()[0].notes,
        vec!["'T' is a type parameter: it stands for whatever type the caller chooses, which might not be int"]
    );
    assert_eq!(
        check("fn pick<A, B>(a: A, b: B) -> A { b } fn main() { }").unwrap_err()[0].notes,
        vec!["'A' and 'B' are different type parameters, so they may be different types"]
    );
    // Nothing is known about a type parameter, so operators don't apply.
    let errors = check("fn add<T>(a: T, b: T) -> T { a + b } fn main() { }").unwrap_err();
    assert_eq!(errors[0].message, "cannot apply '+' to T and T");
    assert!(errors[0].notes[0].contains("'T' is a type parameter"));
    assert_eq!(
        error("fn same<T>(a: T, b: T) -> bool { a == b } fn main() { }").0,
        "cannot apply '==' to T and T"
    );
    assert_eq!(
        error("fn get<T>(x: T) -> int { x.size } fn main() { }").0,
        "T has no field 'size'"
    );
}

#[test]
fn bad_type_parameters() {
    assert_eq!(
        error("fn f<T>(x: int) { } fn main() { }").0,
        "type parameter 'T' of function 'f' is never used"
    );
    assert_eq!(
        error("struct Tag<T> { name: str } fn main() { }").0,
        "type parameter 'T' of struct 'Tag' is never used"
    );
    assert_eq!(
        error("enum E<T> { A } fn main() { }").0,
        "type parameter 'T' of enum 'E' is never used"
    );
    assert_eq!(
        error("fn f<T, T>(x: T) { } fn main() { }").0,
        "type parameter 'T' is declared more than once"
    );
    // A clash with a type's name is one error, not a cascade.
    assert_eq!(
        error("struct P { x: int } fn f<P>(x: P) { } fn main() { }").0,
        "type parameter 'P' has the same name as a type"
    );
    assert_eq!(
        error("fn f<int>(x: int) { } fn main() { }").0,
        "'int' is a built-in type, so it can't be a type parameter"
    );
    // A type parameter belongs to its own definition.
    assert_eq!(
        error("fn f<T>(x: T) { } fn g(y: T) { } fn main() { }").0,
        "cannot find type 'T'"
    );
}

#[test]
fn partly_known_types_need_annotations() {
    let src = generic("fn main() { let x = None; }");
    let errors = check(&src).unwrap_err();
    assert_eq!(
        errors[0].message,
        "type annotations needed: cannot infer the type of variable 'x'"
    );
    assert_eq!(
        errors[0].help.as_deref(),
        Some("add a type, for example `x: Option<int>`")
    );
    assert_eq!(
        errors[0].notes,
        vec!["its type is only partly known: Option<_>"]
    );
    // Using it is enough.
    generic_ok("fn main() { let x = None; let y: Option<int> = x; }");
}

#[test]
fn generic_equality_depends_on_type_arguments() {
    generic_ok("fn main() -> bool { Some(1) == None }");
    generic_ok("fn main() -> bool { Pair { first: \"a\", second: Seq::Cons(1, Seq::Nil) } == Pair { first: \"a\", second: Seq::Nil } }");
    // Equality on an unknown argument decides what it can be.
    generic_ok("fn main() -> bool { let n = None; n == Some(1.5) }");
    let (msg, _) = generic_error("fn main() -> bool { let a = Some(fn() { }); a == a }");
    assert_eq!(
        msg,
        "cannot apply '==' to Option<() -> void> and Option<() -> void>"
    );
    // A definition that holds a function can't be compared, whatever its arguments.
    let (msg, _) = error("struct F<T> { f: (T) -> int } fn main() -> bool { let a = F { f: fn(x: int) { x } }; a == a }");
    assert_eq!(msg, "cannot apply '==' to F<int> and F<int>");
}

#[test]
fn generic_matches_are_exhaustive() {
    generic_ok(
        "fn get<T>(o: Option<T>, d: T) -> T { match o { Some(x) => x, None => d } } fn main() { }",
    );
    let (msg, at) = generic_error(
        "fn depth(o: Option<Option<int>>) -> int { match o { Some(Some(_)) => 2, None => 0 } } fn main() { }",
    );
    assert_eq!(msg, "non-exhaustive match: `Some(None)` not covered");
    assert_eq!(at, "o");
    assert_eq!(
        generic_note(
            "fn f(o: Option<bool>) -> int { match o { Some(true) => 1, None => 0 } } fn main() { }"
        ),
        "the value matched on has type Option<bool>"
    );
    // Patterns take their types from the value's type arguments.
    assert_eq!(
        generic_error(
            "fn f(o: Option<int>) -> int { match o { Some(\"s\") => 1, _ => 0 } } fn main() { }"
        )
        .0,
        "mismatched types: this pattern matches str, but the value is int"
    );
    generic_ok("fn f(p: Pair<int, bool>) -> int { match p { Pair { first, second: true } => first, Pair { .. } => 0 } } fn main() { }");
}

// ---- The prelude and `?` ---------------------------------------------------------

#[test]
fn prelude_types_are_always_available() {
    ok("fn f(o: Option<int>, r: Result<str, int>) -> bool { (o == Some(1)) && (r == Ok(\"a\")) } fn main() { }");
    // Bare variants are the prelude's; writing the enum's name works too.
    ok("fn main() -> bool { let a: Option<int> = Option::Some(1); a == Some(1) }");
    ok("fn f(r: Result<int, str>) -> int { match r { Ok(n) => n, Err(_) => 0 } } fn main() { }");
    let (msg, at) = error("fn f(o: Option<int>) -> int { match o { Some(n) => n } } fn main() { }");
    assert_eq!(msg, "non-exhaustive match: `None` not covered");
    assert_eq!(at, "o");
    assert_eq!(
        help("fn f(o: Option<int>) -> int { match o { Some(n) => n } } fn main() { }"),
        "add an arm for it: `None => ...`"
    );
    assert_eq!(
        error("fn main() { let x: Option<int> = Some(1, 2); }").0,
        "variant 'Some' holds 1 value but 2 were given"
    );
    assert_eq!(
        error("fn main() { let x: Option<int> = None(1); }").0,
        "variant 'None' holds no values, so it can't be called"
    );
    assert_eq!(
        error("enum Option<T> { Yes(T) } fn main() { }").0,
        "'Option' is defined in the prelude, so it can't be redefined"
    );
}

#[test]
fn question_mark_passes_on_errors() {
    ok("fn d(s: str) -> Result<int, str> { Ok(1) }
        fn sum(a: str, b: str) -> Result<int, str> { Ok(d(a)? + d(b)?) }
        fn main() { }");
    ok("fn get() -> Option<int> { None }
        fn twice() -> Option<int> { let x = get()?; Some(x * 2) }
        fn main() { }");
    // The value's type is the Ok type, and the function's Ok type can differ.
    ok("fn d() -> Result<int, str> { Ok(1) }
        fn f() -> Result<bool, str> { let n: int = d()?; Ok(n > 0) }
        fn main() { }");
    // A closure's return type is inferred from its `?`.
    ok("fn d() -> Result<int, str> { Ok(1) }
        fn main() { let f = fn() { let n = d()?; Ok(n + 1) }; let r: Result<int, str> = f(); }");
}

#[test]
fn question_mark_errors() {
    let src = "fn d() -> Result<int, str> { Ok(1) }";
    let err = |body: &str| {
        check(&format!("{src} {body} fn main() {{ }}"))
            .unwrap_err()
            .remove(0)
    };

    let e = err("fn f() -> int { d()? }");
    assert_eq!(e.message, "'?' on a Result can only be used in a function that returns a Result, but function 'f' returns int");
    assert_eq!(
        e.help.as_deref(),
        Some("change the return type to `Result<int, str>`, or use `match`")
    );

    let e = err("fn f() -> Result<int, int> { Ok(d()?) }");
    assert_eq!(e.message, "mismatched types: this '?' passes on an error of type str, but function 'f' returns errors of type int");

    let e = err("fn f() -> Option<int> { Some(d()?) }");
    assert_eq!(e.message, "'?' on a Result can only be used in a function that returns a Result, but function 'f' returns Option<int>");
    assert_eq!(e.help.as_deref(), Some("use `match` to handle it here"));

    let e = err("fn f() -> int { let x = 5; x? }");
    assert_eq!(
        e.message,
        "'?' can only be used on an Option or a Result, but this is int"
    );

    let e = check(&format!("{src} fn main() {{ d()?; }}"))
        .unwrap_err()
        .remove(0);
    assert_eq!(e.message, "'?' on a Result can only be used in a function that returns a Result, but function 'main' returns void");
    assert_eq!(
        e.help.as_deref(),
        Some("handle the error with `match` instead")
    );

    let e = err("fn f() { let g = fn(r) { r? }; }");
    assert_eq!(
        e.message,
        "type annotations needed: the type of this value must be known to use '?' on it"
    );
}

// ---- Methods -------------------------------------------------------------------

const POINT: &str = "struct Point { x: int, y: int }
impl Point {
    fn origin() -> Point { Point { x: 0, y: 0 } }
    fn add(self, other: Point) -> Point { Point { x: self.x + other.x, y: self.y + other.y } }
    fn sum(self) -> int { self.x + self.y }
}
";

fn with_point(src: &str) -> String {
    format!("{POINT}{src}")
}

#[test]
fn methods_and_associated_functions() {
    ok(&with_point(
        "fn main() -> int { Point::origin().add(Point { x: 1, y: 2 }).sum() }",
    ));
    // An associated function is a value; a method is called on one.
    ok(&with_point(
        "fn main() -> int { let make = Point::origin; make().sum() }",
    ));
    // Methods can call each other, and be used before they're defined.
    ok("fn main() -> int { Num { n: 3 }.twice() }
        impl Num { fn twice(self) -> int { self.plus(self.n) } fn plus(self, k: int) -> int { self.n + k } }
        struct Num { n: int }");
    // A field holding a function is called like any other.
    ok("struct S { f: (int) -> int } fn main() -> int { let s = S { f: fn(n) { n + 1 } }; s.f(1) }");
    // Enums have methods too.
    ok("enum Light { On, Off }
        impl Light { fn flip(self) -> Light { match self { Light::On => Light::Off, Light::Off => Light::On } } }
        fn main() -> bool { Light::On.flip() == Light::Off }");
}

#[test]
fn generic_methods() {
    let list = "enum Seq<T> { Nil, Cons(T, Seq<T>) }
                impl<T> Seq<T> {
                    fn empty() -> Seq<T> { Seq::Nil }
                    fn push(self, x: T) -> Seq<T> { Seq::Cons(x, self) }
                    fn map<U>(self, f: (T) -> U) -> Seq<U> {
                        match self { Seq::Nil => Seq::Nil, Seq::Cons(x, t) => Seq::Cons(f(x), t.map(f)) }
                    }
                }";
    ok(&format!("{list} fn main() -> Seq<str> {{ Seq::empty().push(1).map(fn(n) {{ if n > 0 {{ \"pos\" }} else {{ \"neg\" }} }}) }}"));
    let (msg, at) = error(&format!(
        "{list} fn main() {{ let xs: Seq<int> = Seq::empty(); xs.push(\"s\"); }}"
    ));
    assert_eq!(
        msg,
        "mismatched types: parameter 'x' of method 'Seq::push' expects int, found str"
    );
    assert_eq!(at, "\"s\"");
    // The receiver's type arguments fix the impl's type parameters.
    assert_eq!(
        error(&format!(
            "{list} fn main() -> Seq<str> {{ Seq::Cons(1, Seq::Nil).map(fn(n) {{ n }}) }}"
        ))
        .0,
        "mismatched types: function 'main' is declared to return Seq<str>, but this is Seq<int>"
    );
}

#[test]
fn prelude_methods() {
    ok("fn main() -> int { Some(1).map(fn(n) { n + 1 }).unwrap_or(0) }");
    ok("fn parse(s: str) -> Result<int, str> { Ok(1) }
        fn f() -> Result<int, int> { let n = parse(\"1\").map_err(fn(e) { 1 })?; Ok(n) }
        fn main() -> bool { f().is_ok() && parse(\"x\").ok().is_some() }");
    assert_eq!(
        error("fn main() { Some(1).unwrap_or(\"none\"); }").0,
        "mismatched types: parameter 'default' of method 'Option::unwrap_or' expects int, found str"
    );
}

#[test]
fn method_call_errors() {
    let err = |src: &str| error(&with_point(src));
    assert_eq!(
        err("fn main() { Point::origin().sum(1); }").0,
        "method 'Point::sum' takes 0 arguments but 1 was given"
    );
    let (msg, at) = err("fn main() { Point::origin().total(); }");
    assert_eq!(msg, "struct 'Point' has no method 'total'");
    assert_eq!(at, "total");
    assert_eq!(
        help(&with_point(
            "fn main() { Point::origin().ad(Point::origin()); }"
        )),
        "a method with a similar name exists: 'add'"
    );
    assert_eq!(
        help(&with_point("fn main() { Point::origin().frobnicate(); }")),
        "its methods are: add, origin, sum"
    );
    assert_eq!(
        err("fn main() { Point::origin().origin(); }").0,
        "'origin' is an associated function of 'Point', not a method, so it isn't called on a value"
    );
    assert_eq!(
        err("fn main() { Point::sum(Point::origin()); }").0,
        "'sum' is a method of 'Point', so it is called on a value"
    );
    let (msg, _) = err("fn main() { let f = Point::origin().sum; }");
    assert_eq!(msg, "'sum' is a function of 'Point', not a field");
    assert_eq!(
        err("fn main() { let n = 1; n.absolute(); }").0,
        "int has no method 'absolute'"
    );
    assert_eq!(
        err("fn main() { let f = fn(p) { p.sum() }; }").0,
        "type annotations needed: the type of this value must be known to call its method 'sum'"
    );
}

#[test]
fn impl_errors() {
    assert_eq!(
        error("struct P { x: int } impl P { fn x(self) -> int { 1 } } fn main() { }").0,
        "struct 'P' has a field named 'x', so it can't also have a method with that name"
    );
    assert_eq!(
        error("enum E { A } impl E { fn A() { } } fn main() { }").0,
        "enum 'E' has a variant named 'A', so it can't also have a method with that name"
    );
    assert_eq!(
        error("struct P { } impl P { fn f(self) { } } impl P { fn f(self) { } } fn main() { }").0,
        "'P' already has a method named 'f'"
    );
    assert_eq!(
        error("impl<T> Option<T> { fn f(self) { } } fn main() { }").0,
        "methods for 'Option' can only be defined where 'Option' is defined, in the prelude"
    );
    let errors =
        check("struct B<T> { v: T } impl B<int> { fn f(self) { } } fn main() { }").unwrap_err();
    assert_eq!(
        errors[0].message,
        "an impl for 'B' must be for all of it: `impl<T> B<T>`"
    );
    assert_eq!(
        errors[0].help.as_deref(),
        Some("write `impl<T> B<T> { ... }`")
    );
    assert_eq!(
        error("impl Nope { } fn main() { }").0,
        "cannot find type 'Nope'"
    );
    assert_eq!(
        error("struct B<T> { v: T } impl<T> B<T> { fn f<T>(self) { } } fn main() { }").0,
        "type parameter 'T' is already declared by the impl"
    );
    assert_eq!(
        error("struct P { } impl P { fn f(self, n) { } } fn main() { }").0,
        "parameter 'n' of 'P::f' needs a type annotation"
    );
    // A method's body is checked like any function's.
    assert_eq!(
        error("struct P { } impl P { fn f(self) -> int { true } } fn main() { }").0,
        "mismatched types: function 'P::f' is declared to return int, but this is bool"
    );
}

// ---- Loops and iterators ---------------------------------------------------------

#[test]
fn for_loops_take_iters_and_values_that_implement_into_iter() {
    ok("fn main() { for i in 0..3 { let x: int = i; } }");
    ok("fn main() { for s in Iter::once(\"a\") { let x: str = s; } }");
    ok("fn main() { for x in Some(1.5) { let y: float = x; } }");
    ok("struct Bag { n: int }
        impl IntoIter<int> for Bag { fn iter(self) -> Iter<int> { 0..self.n } }
        fn main() { for x in (Bag { n: 2 }) { let y: int = x; } }");
    ok("enum Pair<T> { Two(T, T) }
        impl<T> IntoIter<T> for Pair<T> { fn iter(self) -> Iter<T> { match self { Pair::Two(a, b) => [a, b].iter() } } }
        fn main() { for x in Pair::Two(\"a\", \"b\") { let y: str = x; } }");
    ok(
        "fn evens(xs: Iter<int>) -> Iter<int> { xs.filter(fn(x) { x % 2 == 0 }) }
        fn main() -> int { evens(0..10).map(fn(x) { x * 3 }).fold(0, fn(a, b) { a + b }) }",
    );
    // The loop variable's type is inferred from what is looped over.
    assert_eq!(
        error("fn main() { for s in Iter::once(\"a\") { let x: int = s; } }").0,
        "mismatched types: 'x' is declared as int but was given str"
    );
}

#[test]
fn things_that_cant_be_looped_over() {
    assert_eq!(
        error("fn main() { for c in \"abc\" { } }"),
        ("str can't be looped over".into(), "\"abc\"".into())
    );
    assert_eq!(
        error("struct P { x: int } fn main() { for c in (P { x: 1 }) { } }").0,
        "'P' can't be looped over, since it doesn't implement IntoIter"
    );
    // A method named `iter` isn't enough: a loop calls it through the trait.
    let src = "struct P { x: int } impl P { fn iter(self) -> Iter<int> { 0..self.x } }
               fn main() { for c in (P { x: 1 }) { } }";
    assert_eq!(
        error(src).0,
        "'P' can't be looped over, since it doesn't implement IntoIter"
    );
    assert_eq!(
        help(src),
        "move its method `iter` into `impl IntoIter<...> for P { ... }`"
    );
    assert!(help("fn main() { for c in 5 { } }").contains("a range `0..n`"));
    assert_eq!(
        error("fn main() { for x in 0..1.5 { } }").0,
        "mismatched types: argument 2 of function 'Iter::range' expects int, found float"
    );
}

#[test]
fn loop_variables_are_immutable() {
    assert_eq!(
        error("fn main() { for i in 0..3 { i = 1; } }").0,
        "cannot assign to 'i' because it is a loop variable"
    );
}

#[test]
fn break_and_continue_need_a_loop() {
    ok("fn main() { while true { break; } for i in 0..3 { continue; } }");
    assert_eq!(
        error("fn main() { break; }"),
        ("'break' outside a loop".into(), "break".into())
    );
    let errors =
        check("fn main() { for i in 0..3 { let f = fn() -> void { continue; }; } }").unwrap_err();
    assert_eq!(errors[0].message, "'continue' outside a loop");
    assert!(errors[0].notes[0].contains("a closure's body is a function of its own"));
    // `break` never produces a value, so a match arm can end in one.
    ok("fn main() { for o in Some(1) { let x: int = match Some(o) { Some(v) => v, None => { break; } }; } }");
}

#[test]
fn iter_is_a_prelude_type() {
    assert_eq!(
        error("struct Iter { x: int } fn main() { }").0,
        "'Iter' is defined in the prelude, so it can't be redefined"
    );
    let errors =
        check("fn main() { let it: Iter<int> = Iter { step: fn() { None } }; }").unwrap_err();
    assert_eq!(
        errors[0].message,
        "struct 'Iter' has private fields, so it can only be built in the prelude"
    );
}

// ---- Lists ---------------------------------------------------------------------

#[test]
fn list_types() {
    ok("fn main() { let xs: List<int> = [1, 2]; let e: List<str> = []; let n: List<List<int>> = [xs, []]; }");
    ok("fn first<T>(xs: List<T>) -> Option<T> { xs.get(0) } fn main() -> int { first([1]).unwrap_or(0) }");
    assert_eq!(
        error("fn main() { let xs = [1, \"two\"]; }"),
        (
            "mismatched types: this list's values are int, but this one is str".into(),
            "\"two\"".into()
        )
    );
    assert_eq!(
        error("fn main() { let x: str = [1, 2][0]; }").0,
        "mismatched types: 'x' is declared as str but was given int"
    );
    assert_eq!(
        error("fn main() { let x = [1][true]; }").0,
        "mismatched types: a list's index is an int, found bool"
    );
    assert_eq!(
        error("fn main() { let x = 5[0]; }").0,
        "int can't be indexed"
    );
    assert_eq!(
        error("fn main() { let xs = []; }").0,
        "type annotations needed: cannot infer the type of variable 'xs'"
    );
    // Lists compare like the values in them.
    ok("fn main() { let same = [1] == [2]; }");
    assert!(check("fn main() { let same = [fn() { 1 }] == []; }").is_err());
}

#[test]
fn lists_are_built_in() {
    assert_eq!(
        error("fn main() { let xs = List {}; }").0,
        "'List' is built in, so it has no fields"
    );
    assert!(help("fn main() { let xs = List {}; }").contains("`[a, b, c]`"));
    assert_eq!(
        error("enum List { A } fn main() {}").0,
        "'List' is defined in the prelude, so it can't be redefined"
    );
}

#[test]
fn list_elements_cant_be_assigned() {
    let err = Parser::new(
        tokenize("fn main() { var xs = [1]; xs[0] = 2; }")
            .unwrap()
            .into_iter(),
    )
    .parse()
    .unwrap_err();
    assert_eq!(err.message, "cannot assign to an element of a list");
    assert_eq!(
        err.help.unwrap(),
        "lists can't be changed; make a new one instead: `xs = xs.set(0, ...)`"
    );
}

#[test]
fn built_in_types_have_methods() {
    ok("fn main() -> int {
            let words: List<str> = \" a b \".trim().split(\" \");
            let n: Option<int> = \"42\".parse_int();
            let x: float = 2.5.floor() + 3.to_float();
            let s: str = true.to_str() + 1.to_str() + x.to_str();
            words.len() + s.len() + n.unwrap_or(0) + (-3).abs().max(2)
        }");
    assert_eq!(
        error("fn main() { \"a\".len(1); }").0,
        "method 'str::len' takes 0 arguments but 1 was given"
    );
    assert_eq!(
        error("fn main() { \"a\".index_of(\"a\"); }").0,
        "method 'index_of' of 'str' is private"
    );
    assert_eq!(
        error("fn main() { let b = true; b.not(); }").0,
        "bool has no method 'not'"
    );
    assert_eq!(
        error("impl int { fn double(self) -> int { self * 2 } } fn main() {}").0,
        "methods for 'int' can only be defined in the prelude"
    );
}

#[test]
fn template_strings_take_values_that_implement_show() {
    ok("struct P { x: int }
        impl Show for P { fn to_str(self) -> str { \"P({self.x})\" } }
        fn main() -> str { \"{1} {2.5} {true} {\"s\"} {P { x: 1 }} {[1].len()} {P { x: 2 }.to_str()}\" }");
    let (msg, text) = error("fn main() { let xs = [1]; let s = \"{xs}\"; }");
    assert_eq!(
        (msg.as_str(), text.as_str()),
        (
            "'List' can't be put in a template string, since it doesn't implement Show",
            "xs"
        )
    );
    assert_eq!(
        error("fn f<T>(x: T) -> str { \"{x}\" } fn main() {}").0,
        "T can't be put in a template string"
    );
    // A method named `to_str` isn't enough: a template calls it through
    // the trait.
    let src = "struct P { x: int } impl P { fn to_str(self) -> str { \"p\" } }
               fn main() { let s = \"{P { x: 1 }}\"; }";
    assert_eq!(
        error(src).0,
        "'P' can't be put in a template string, since it doesn't implement Show"
    );
    assert_eq!(
        help(src),
        "move its method `to_str` into `impl Show for P { ... }`"
    );
    assert_eq!(
        help("struct P { x: int } fn main() { let s = \"{P { x: 1 }}\"; }"),
        "write `impl Show for P { fn to_str(self) -> str { ... } }`"
    );
    // The prelude's traits can't be redefined.
    assert_eq!(
        error("trait Show { } fn main() {}").0,
        "'Show' is defined in the prelude, so it can't be redefined"
    );
    assert_eq!(
        error("fn main() { let s = \"{main}\"; }").0,
        "() -> void can't be put in a template string"
    );
    assert_eq!(
        error("fn main() -> int { \"{1}\" }").0,
        "mismatched types: function 'main' is declared to return int, but this is str"
    );
}

#[test]
fn or_patterns() {
    ok("enum S { A(int), B(int, str), C }
        fn f(s: S, o: Option<bool>) -> int {
            let n = match s { S::A(n) | S::B(n, _) => n, S::C => 0 };
            match o { Some(true) | None => n, Some(false) => 0 }
        }
        fn main() {}");
    assert_eq!(
        error("fn f(o: Option<int>) -> int { match o { Some(x) | None => x } } fn main() {}").0,
        "'x' isn't bound in this alternative of the pattern"
    );
    assert_eq!(
        error("fn f(o: Option<int>) -> int { match o { None | Some(x) => 1 } } fn main() {}").0,
        "'x' is bound in this alternative of the pattern, but not the first"
    );
    assert_eq!(
        error("enum E { A(int), B(str) } fn f(e: E) -> int { match e { E::A(x) | E::B(x) => 1 } } fn main() {}").0,
        "mismatched types: 'x' is int in the first alternative of this pattern, but str in this one"
    );
    assert_eq!(
        error("fn f(o: Option<bool>) -> int { match o { Some(true) | None => 1 } } fn main() {}").0,
        "non-exhaustive match: `Some(false)` not covered"
    );
    let (msg, text) =
        error("fn f(n: int) -> int { match n { 1 | 2 => 1, 2 | 1 => 2, _ => 3 } } fn main() {}");
    assert_eq!(
        (msg.as_str(), text.as_str()),
        ("unreachable pattern", "2 | 1")
    );
}

#[test]
fn else_if_chains_have_one_type() {
    ok("fn f(n: int) -> str { if n < 0 { \"neg\" } else if n == 0 { \"zero\" } else { \"pos\" } } fn main() {}");
    ok("fn main() { let n = 1; if n == 0 { println(0); } else if n == 1 { println(1); } }");
    assert_eq!(
        error("fn f(n: int) -> int { if n < 0 { 1 } else if n == 0 { \"zero\" } else { 2 } } fn main() {}").0,
        "'if' and 'else' have incompatible types: str and int"
    );
}

#[test]
fn tuples() {
    ok("fn f(p: (int, str)) -> (str, int) { (p.1, p.0) }
        fn main() { let (s, n) = f((1, \"a\")); let t: ((int, int), bool) = ((n, 2), s == \"a\"); }");
    ok("struct S { pair: (int, Option<str>) } fn main() { let s = S { pair: (1, None) }; }");
    ok("fn main() { let f: ((int, int)) -> int = fn(t) { t.0 }; }");
    assert_eq!(
        error("fn main() { let t = (1, 2); let x: str = t.1; }").0,
        "mismatched types: 'x' is declared as str but was given int"
    );
    assert_eq!(
        error("fn main() { let t = (1, 2); t.2; }"),
        ("(int, int) has no field '2'".to_string(), "2".to_string())
    );
    assert_eq!(
        help("fn main() { let t = (1, 2); t.2; }"),
        "its values are `.0` to `.1`"
    );
    assert_eq!(
        error("fn main() { let t = (1, 2); t.x; }").0,
        "(int, int) has no field 'x'"
    );
    assert_eq!(
        error("fn main() { let p = (1, \"a\"); p == (1, 2); }").0,
        "cannot apply '==' to (int, str) and (int, int)"
    );
    assert!(
        error("fn main() { let t = (1, fn() -> int { 1 }); t == t; }")
            .0
            .starts_with("cannot apply '=='")
    );
}

#[test]
fn tuple_patterns() {
    ok("fn main() -> int { match (1, true) { (0, _) => 0, (n, true) => n, (_, false) => 2 } }");
    let (msg, _) = error("fn main() -> int { match (1, true) { (0, _) => 0, (_, true) => 1 } }");
    assert_eq!(msg, "non-exhaustive match: `(_, false)` not covered");
    assert_eq!(
        error("fn main() { match (1, 2) { (a, b, c) => 0 }; }").0,
        "mismatched types: this pattern matches (_, _, _), but the value is (int, int)"
    );
    assert_eq!(
        error("fn main() { let (a, a) = (1, 2); }").0,
        "'a' is bound more than once in this pattern"
    );
}

#[test]
fn let_and_for_patterns_must_match_every_value() {
    ok("struct P { x: int, y: int } fn main() { let P { x, .. } = P { x: 1, y: 2 }; let _ = x; }");
    ok("fn main() { for (i, s) in [(1, \"a\")] { let n: int = i; } }");
    assert_eq!(
        error("fn main() { let Some(x) = Some(1); }"),
        (
            "this pattern doesn't match every value: `None` isn't covered".to_string(),
            "Some(x)".to_string()
        )
    );
    assert_eq!(
        help("fn main() { let Some(x) = Some(1); }"),
        "use `match` to handle the values it doesn't match"
    );
    assert_eq!(
        error("fn main() { let (0, x) = (1, 2); }").0,
        "this pattern doesn't match every value"
    );
    assert_eq!(
        error("fn main() { for (a, true) in [(1, false)] { } }").0,
        "this pattern doesn't match every value: `(_, false)` isn't covered"
    );
    assert_eq!(
        error("fn main() { let (a, b) = (1, 2); a = 3; }").0,
        "cannot assign to 'a' because it is bound by a pattern"
    );
    assert_eq!(
        error("fn main() { let (a, b) = (None, 1); }").0,
        "type annotations needed: cannot infer the type of the value of this pattern"
    );
    assert_eq!(
        help("fn main() { let (a, b) = (None, 1); }"),
        "add a type, for example `(a, b): (Option<int>, int)`"
    );
    assert_eq!(
        error("fn main() { let (a, b): (int, str) = (1, 2); }").0,
        "mismatched types: this pattern is declared as (int, str) but was given (int, int)"
    );
}

#[test]
fn bounds_let_generic_bodies_compare() {
    ok("fn contains<T: Eq>(xs: List<T>, x: T) -> bool { xs.any(fn(y) { y == x }) }
        fn main() -> bool { contains([1, 2], 2) && contains([[\"a\"]], [\"a\"]) && contains([1.5], 1.5) }");
    // `Hash` and `Ord` imply `Eq`.
    ok(
        "fn f<K: Hash, T: Ord>(a: K, b: K, c: T, d: T) -> bool { a == b && c != d }
        fn main() -> bool { f(\"a\", \"b\", Some(1), None) }",
    );
    ok("fn f<T: Eq + Hash>(a: T) -> bool { a == a } fn main() -> bool { f(1) }");
    // A bounded parameter passes its bounds on, and a bounded generic type
    // can be compared.
    ok(
        "fn f<T: Eq>(a: T) -> bool { g(a) && Some(a) == Some(a) && (a, 1) == (a, 1) }
        fn g<U: Eq>(b: U) -> bool { b == b }
        fn main() -> bool { f(true) }",
    );

    let (msg, text) = error("fn f<T>(a: T) -> bool { a == a } fn main() {}");
    assert_eq!(
        (msg.as_str(), text.as_str()),
        ("cannot apply '==' to T and T", "a == a")
    );
    assert_eq!(
        help("fn f<T>(a: T) -> bool { a == a } fn main() {}"),
        "add a bound where 'T' is declared: `T: Eq`"
    );
    // An `Eq` parameter isn't enough for a `Hash` one.
    let (msg, _) =
        error("fn f<T: Eq>(a: T) -> T { g(a) } fn g<K: Hash>(k: K) -> K { k } fn main() {}");
    assert_eq!(
        msg,
        "mismatched types: parameter 'k' of function 'g' expects {Hash}, found T"
    );
}

#[test]
fn bounds_are_checked_where_generics_are_used() {
    let floats = "fn f<K: Hash>(k: K) -> K { k } fn main() { f(1.5); }";
    let (msg, text) = error(floats);
    assert_eq!(
        msg,
        "mismatched types: parameter 'k' of function 'f' expects {Hash}, found float"
    );
    assert_eq!(text, "1.5");
    assert!(check(floats).unwrap_err()[0].notes[0].contains("NaN isn't equal to itself"));
    // `Ord` rules out floats and functions too; `Eq` rules out functions.
    error("fn f<T: Ord>(x: T) -> T { x } fn main() { f([0.5]); }");
    error("fn f<T: Eq>(x: T) -> T { x } fn main() { f(fn() { }); }");
    ok("fn f<T: Eq>(x: T) -> T { x } fn main() { f(0.5); }");
    ok("fn f<T: Ord + Hash>(x: T) -> T { x } fn main() { f((1, \"a\", [true], Some(2))); }");

    // Through a struct or enum, the field to blame is named.
    let src = "struct P { x: float } fn f<K: Hash>(k: K) -> K { k } fn main() { f(P { x: 1.0 }); }";
    let notes = check(src).unwrap_err()[0].notes.join("\n");
    assert_eq!(notes, "P isn't Hash, because its field 'x' is float");

    // An inferred type argument must meet the bound once it is known.
    let (msg, _) =
        error("struct S<K: Hash> { keys: List<K> } fn main() { let t = S { keys: [1.5] }; }");
    assert_eq!(
        msg,
        "mismatched types: field 'keys' of 'S' is List<{Hash}>, but was given List<float>"
    );
}

#[test]
fn bounds_are_checked_in_written_types() {
    let (msg, text) = error(
        "struct M<K: Hash, V> { k: List<K>, v: List<V> } fn f(m: M<float, int>) {} fn main() {}",
    );
    assert_eq!(
        msg,
        "type 'M' needs its type argument 'K' to be Hash, but float isn't"
    );
    assert_eq!(text, "M<float, int>");
    let src =
        "struct M<K: Hash, V> { k: List<K>, v: List<V> } fn g<K, V>(m: M<K, V>) {} fn main() {}";
    assert_eq!(help(src), "add a bound where 'K' is declared: `K: Hash`");
    ok("struct M<K: Hash, V> { k: List<K>, v: List<V> } fn g<K: Hash + Ord, V>(m: M<K, V>) {} fn main() {}");
    // `Ord` doesn't imply `Hash`.
    error("struct M<K: Hash, V> { k: List<K>, v: List<V> } fn g<K: Ord, V>(m: M<K, V>) {} fn main() {}");
    // Fields are checked once every type's fields are known, so a type
    // declared later counts.
    let (msg, _) = error(
        "struct M<K: Hash> { k: List<K> } struct N { m: M<P> } struct P { x: float } fn main() {}",
    );
    assert_eq!(
        msg,
        "type 'M' needs its type argument 'K' to be Hash, but P isn't"
    );
    ok("struct M<K: Hash> { k: List<K> } struct N { m: M<P> } struct P { x: int } fn main() {}");
    // Recursive types have a trait if the rest of them does.
    ok("enum Tree { Leaf, Node(Tree, int, Tree) } fn f<K: Ord>(k: K) -> K { k } fn main() { f(Tree::Leaf); }");
}

#[test]
fn impls_repeat_their_types_bounds() {
    let src = "struct M<K: Hash, V> { k: List<K>, v: List<V> } impl<K, V> M<K, V> { fn n(self) -> int { 0 } } fn main() {}";
    let (msg, text) = error(src);
    assert_eq!(
        msg,
        "type parameter 'K' of the impl for 'M' needs the bounds 'M' gives it"
    );
    assert_eq!(text, "K");
    assert_eq!(
        help(src),
        "write `K: Hash`, as in `impl<K: Hash, V> M<K, V>`"
    );
    ok("struct M<K: Hash, V> { k: List<K>, v: List<V> }
        impl<K: Hash, V> M<K, V> { fn has(self, k: K) -> bool { self.k.any(fn(x) { x == k }) } }
        fn main() -> bool { M { k: [1], v: [2] }.has(1) }");
    // An impl can ask for more, which its methods' receivers must have.
    let src = "struct W<T> { x: T }
        impl<T: Ord> W<T> { fn same(self, o: T) -> bool { self.x == o } }
        fn main() -> bool { W { x: 1 }.same(1) && W { x: 1.5 }.same(1.5) }";
    let (msg, text) = error(src);
    assert_eq!(msg, "'W::same' needs 'T' to be Ord, but here it is float");
    assert_eq!(text, "W { x: 1.5 }.same");
    // A method's own type parameters can have bounds.
    ok("struct W<T> { x: T }
        impl<T> W<T> { fn eq<U: Eq>(self, a: U, b: U) -> bool { a == b } }
        fn main() -> bool { W { x: 1 }.eq(\"a\", \"a\") }");
}

#[test]
fn bounds_name_traits() {
    let (msg, text) = error("fn f<T: Display>(x: T) -> T { x } fn main() {}");
    assert_eq!(
        (msg.as_str(), text.as_str()),
        ("cannot find trait 'Display'", "Display")
    );
    assert_eq!(
        help("fn f<T: Ordd>(x: T) -> T { x } fn main() {}"),
        "did you mean 'Ord'?"
    );
}

#[test]
fn ord_types_can_be_compared_with_less_than() {
    ok("struct P { x: int, s: str } enum E { A(P), B }
        fn main() -> bool { \"a\" < \"b\" && false < true && P { x: 1, s: \"a\" } <= P { x: 1, s: \"b\" }
            && E::A(P { x: 1, s: \"\" }) < E::B && [1, 2] > [1] && (1, \"a\") >= (1, \"a\") && None < Some(1) }");
    ok("fn max<T: Ord>(a: T, b: T) -> T { if a < b { b } else { a } } fn main() -> str { max(\"a\", \"b\") }");
    // An unknown type compared with '<' can still turn out to be Ord.
    ok("fn main() -> bool { let f = fn(a, b) { a < b }; f(\"a\", \"b\") }");

    let (msg, _) = error("fn f<T: Eq>(a: T) -> bool { a < a } fn main() {}");
    assert_eq!(msg, "cannot apply '<' to T and T");
    assert_eq!(
        help("fn f<T>(a: T) -> bool { a < a } fn main() {}"),
        "add a bound where 'T' is declared: `T: Ord`"
    );
    let notes = check("struct P { x: float } fn main() -> bool { P { x: 1.0 } < P { x: 2.0 } }")
        .unwrap_err()[0]
        .notes
        .clone();
    assert_eq!(notes[0], "P isn't Ord, because its field 'x' is float");
    error("fn main() -> bool { let f = fn() { }; f < f }");
    // Floats compare with '<', but aren't Ord.
    error("fn f<T: Ord>(a: T) -> T { a } fn main() { f(1.0); }");
}

#[test]
fn ord_types_have_a_compare_method() {
    ok("struct P { name: str, age: int }
        fn by_age(a: P, b: P) -> Ordering { a.age.compare(b.age).then(a.name.compare(b.name)) }
        fn generic<T: Ord>(a: T, b: T) -> Ordering { a.compare(b).reverse() }
        fn main() -> bool { generic([1], [2]) == Ordering::Greater && (1, true).compare((1, false)) == Ordering::Greater }");
    // A type's own `compare` comes first.
    ok(
        "struct V { x: int } impl V { fn compare(self, o: V) -> int { self.x - o.x } }
        fn main() -> int { V { x: 1 }.compare(V { x: 2 }) }",
    );

    let (msg, text) = error("fn f<T: Eq>(a: T) -> Ordering { a.compare(a) } fn main() {}");
    assert_eq!(msg, "T has no method 'compare', since it isn't Ord");
    assert_eq!(text, "a.compare");
    let (msg, _) = error("fn main() { 1.5.compare(2.5); }");
    assert_eq!(msg, "float has no method 'compare', since it isn't Ord");
    let (msg, text) = error("fn main() { 1.compare(\"a\"); }");
    assert_eq!(
        msg,
        "mismatched types: 'compare' compares a value with another int, found str"
    );
    assert_eq!(text, "\"a\"");
    let (msg, _) = error("fn main() { 1.compare(); }");
    assert_eq!(msg, "method 'compare' takes 1 argument but 0 were given");
}

#[test]
fn list_methods_need_their_bounds() {
    ok("fn f<T: Ord>(xs: List<T>) -> Option<T> { xs.sort().dedup().max() } fn main() {}");
    let (msg, text) = error("fn main() { [0.5].sort(); }");
    assert_eq!(
        msg,
        "'List::sort' needs 'T' to be Ord, but here it is float"
    );
    assert_eq!(text, "[0.5].sort");
    let (msg, _) = error("fn f<T>(xs: List<T>, x: T) -> bool { xs.contains(x) } fn main() {}");
    assert_eq!(msg, "'List::contains' needs 'T' to be Eq, but here it is T");
    // Floats can be compared with `==`, and sorted with `sort_by`.
    ok("fn main() -> bool { [0.5].contains(0.5) && [0.5, 0.1].sort_by(fn(a, b) { if a < b { Ordering::Less } else { Ordering::Greater } }) == [0.1, 0.5] }");
}

#[test]
fn void_is_a_value_of_type_void() {
    ok("fn f() -> Result<void, str> { Ok(void) }
        fn g() -> void { return void; }
        fn main() { let v = void; let xs: List<void> = [v, g()]; }");
    // It is `Eq`, `Hash`, and `Ord`, like `bool`.
    ok("fn main() { let a = Ok(void) == Ok(void); let b = void < void; let c = void.compare(void); }");
    ok("fn f<T: Hash + Ord>(x: T) -> T { x } fn main() { f(void); }");
    assert_eq!(
        error("fn main() { let x: int = void; }"),
        (
            "mismatched types: 'x' is declared as int but was given void".to_string(),
            "void".to_string()
        )
    );
    // As a pattern, it matches the one value of type `void`.
    ok("fn main() { match Ok(void) { Ok(void) => {}, Err(e) => println(e) } }");
    assert_eq!(
        error("fn main() { match 1 { void => {} } }"),
        (
            "mismatched types: this pattern matches void, but the value is int".to_string(),
            "void".to_string()
        )
    );
}

#[test]
fn deferred_code_cant_leave_by_itself() {
    for (src, what, at) in [
        ("fn f() -> int { defer { return 1; } 2 }", "return", "1"),
        (
            "fn f() -> Result<int, str> { defer Ok(1)?; Ok(2) }",
            "?",
            "Ok(1)?",
        ),
        (
            "fn f() { while true { defer { break; } } }",
            "break",
            "break",
        ),
        (
            "fn f() { for i in 0..2 { defer { continue; } } }",
            "continue",
            "continue",
        ),
    ] {
        assert_eq!(
            error(src),
            (
                format!("'{what}' can't leave deferred code"),
                at.to_string()
            ),
            "{src}"
        );
    }
    // A loop or a closure inside the deferred code is its own to leave.
    ok("fn f() { defer { for i in 0..3 { if i == 1 { break; } } let g = fn() -> int { return 1; }; g(); } }");
    // And deferred code is type-checked where it is written.
    assert_eq!(
        error("fn f() { defer { let x: int = \"a\"; } }").0,
        "mismatched types: 'x' is declared as int but was given str"
    );
}

#[test]
fn bitwise_operators_take_ints() {
    ok("fn main() -> int { let x = 5; (x & 1) | (x << 2) >> 1 ^ ~x }");
    ok("fn f(xs: List<List<int>>) -> Option<List<int>> { xs.get(0) }\nfn main() {}");
    assert_eq!(
        error("fn main() -> float { 1.5 & 2.0 }"),
        (
            "'&' expects int operands, but the left operand is float".into(),
            "1.5".into()
        )
    );
    assert_eq!(
        error("fn main() -> int { 1 << \"a\" }"),
        (
            "'<<' expects int operands, but the right operand is str".into(),
            "\"a\"".into()
        )
    );
    // On bools, they point at the logical operators.
    assert_eq!(
        help("fn main() -> bool { let a = true; a | false }"),
        "for logical or, write '||'"
    );
    assert_eq!(
        help("fn main() -> bool { true & false }"),
        "for logical and, write '&&'"
    );
    assert_eq!(
        error("fn main() -> int { ~1.5 }"),
        (
            "cannot apply '~' to float; it expects an int".into(),
            "~1.5".into()
        )
    );
    assert_eq!(
        error("fn main() -> int { 1 ^ 2.0 }").0,
        "'^' expects int operands, but the right operand is float"
    );
    assert_eq!(
        help("fn main() -> bool { let a = true; ~a }"),
        "for logical not, write '!'"
    );
    assert_eq!(
        help("fn main() -> bool { let n = 1; !n }"),
        "to flip an int's bits, write '~'"
    );
}

const TRAITS: &str = "
trait Describe { fn name(self) -> str; fn scaled(self, by: int) -> Self; }
trait Loud: Describe { fn shout(self) -> str; }
trait Into<T> { fn into(self) -> T; }
trait Wrap { fn wrap<U>(self, u: U) -> (Self, U); }
struct Point { x: int, y: int }
enum Seq<T> { Nil, Cons(T, Seq<T>) }
";

#[test]
fn traits_are_implemented_and_called() {
    let src = format!(
        "{TRAITS}
        impl Describe for Point {{
            fn name(self) -> str {{ \"point\" }}
            fn scaled(self, by: int) -> Self {{ Point {{ x: self.x * by, y: self.y * by }} }}
        }}
        impl Loud for Point {{ fn shout(self) -> str {{ self.name().to_upper() }} }}
        impl Into<int> for Point {{ fn into(self) -> int {{ self.x + self.y }} }}
        impl<T> Into<List<T>> for Seq<T> {{
            fn into(self) -> List<T> {{ match self {{ Seq::Nil => [], Seq::Cons(x, rest) => [x].concat(rest.into()) }} }}
        }}
        impl Wrap for Point {{ fn wrap<V>(self, v: V) -> (Point, V) {{ (self, v) }} }}
        impl Describe for int {{
            fn name(self) -> str {{ \"int\" }}
            fn scaled(self, by: int) -> int {{ self * by }}
        }}
        fn main() -> int {{
            let p = Point {{ x: 1, y: 2 }}.scaled(2);
            let s: str = p.shout();
            let xs: List<int> = Seq::Cons(1, Seq::Nil).into();
            let w: (Point, bool) = p.wrap(true);
            p.into() + xs.len() + 3.scaled(2)
        }}"
    );
    ok(&src);
}

#[test]
fn impls_of_traits_are_checked_against_the_trait() {
    let with = |impls: &str| format!("{TRAITS} {impls} fn main() {{}}");
    assert_eq!(
        error(&with(
            "impl Into<int> for Point { fn into(self) -> str { \"\" } }"
        )),
        (
            "method 'into' doesn't match its declaration in trait 'Into'".into(),
            "into".into()
        )
    );
    assert_eq!(
        help(&with(
            "impl Into<int> for Point { fn into(self) -> str { \"\" } }"
        )),
        "write `fn into(self) -> int`"
    );
    assert_eq!(
        help(&with(
            "impl Describe for Point { fn name(self) -> str { \"\" } }"
        )),
        "add `fn scaled(self, by: int) -> Point { ... }`"
    );
    assert_eq!(
        error(&with(
            "impl Describe for Point { fn name(self) -> str { \"\" } }"
        ))
        .0,
        "the impl of 'Describe' for 'Point' is missing method 'scaled'"
    );
    assert_eq!(
        error(&with(
            "impl Into<int> for Point { fn into(self) -> int { 1 } fn other(self) {} }"
        )),
        (
            "'other' is not a method of trait 'Into'".into(),
            "other".into()
        )
    );
    // The method's own type parameters can have other names, but must be there.
    assert_eq!(
        help(&with(
            "impl Wrap for Point { fn wrap(self, u: int) -> (Point, int) { (self, u) } }"
        )),
        "write `fn wrap<U>(self, u: U) -> (Point, U)`"
    );
    assert_eq!(
        error(&with("impl Into<int> for Point { fn into(self) -> int { 1 } } impl Into<str> for Point { fn into(self) -> str { \"\" } }")),
        ("'Point' already implements 'Into'".into(), "Into<str>".into())
    );
    assert_eq!(
        error(&with("impl Into for Point { fn into(self) -> int { 1 } }")).0,
        "trait 'Into' takes 1 type argument but 0 were given"
    );
    assert_eq!(
        error(&with(
            "impl Loud for Point { fn shout(self) -> str { \"\" } }"
        )),
        (
            "'Point' implements 'Loud' but not 'Describe', which 'Loud' requires".into(),
            "Loud".into()
        )
    );
    assert_eq!(
        error(&with("impl Ord for Point { }")),
        ("'Ord' can't be implemented by hand".into(), "Ord".into())
    );
    assert_eq!(
        error(&with("impl Point for Point { }")),
        ("'Point' is a type, not a trait".into(), "Point".into())
    );
    assert_eq!(
        error(&with("impl Descrbe for Point { }")).0,
        "cannot find trait 'Descrbe'"
    );
    // A trait's method can't take the name of one the type already has.
    assert_eq!(
        error(&with("impl Point { fn into(self) -> int { 1 } } impl Into<int> for Point { fn into(self) -> int { 1 } }")).0,
        "'Point' already has a method named 'into'"
    );
}

#[test]
fn traits_are_declared_correctly() {
    assert_eq!(
        error("trait A: B { } trait B: A { } fn main() {}").0,
        "trait 'A' requires itself"
    );
    assert_eq!(
        error("trait A: Nope { } fn main() {}").0,
        "cannot find trait 'Nope'"
    );
    assert_eq!(
        error("trait A: Ord { } fn main() {}").0,
        "trait 'A' can't require the built-in trait 'Ord'"
    );
    assert_eq!(
        error("trait A { fn f(self) -> int { 1 } } fn main() {}"),
        (
            "method 'f' of trait 'A' can't have a body yet".into(),
            "f".into()
        )
    );
    assert_eq!(
        error("trait A { fn f(self); fn f(self); } fn main() {}").0,
        "trait 'A' declares 'f' more than once"
    );
    assert_eq!(
        error("struct A {} trait A { } fn main() {}").0,
        "'A' is defined more than once"
    );
    assert_eq!(
        error("trait Eq { } fn main() {}").0,
        "'Eq' is a built-in trait, so it can't be redefined"
    );
    assert_eq!(
        error("trait A<Self> { } fn main() {}").0,
        "'Self' can't be the name of a type parameter"
    );
}

#[test]
fn traits_are_not_types_or_bounds_yet() {
    assert_eq!(
        error("trait A { } fn f(a: A) {} fn main() {}"),
        ("'A' is a trait, not a type".into(), "A".into())
    );
    assert_eq!(
        error("trait A { } fn f<T: A>(t: T) {} fn main() {}"),
        ("trait 'A' can't be a bound yet".into(), "A".into())
    );
}

#[test]
fn self_names_the_impls_type() {
    ok("struct P { x: int } impl P { fn new(x: int) -> Self { P { x } } fn get(self) -> int { let p: Self = self; p.x } }
        fn main() -> int { P::new(1).get() }");
    ok("enum S<T> { A(T) } impl<T> S<T> { fn get(self) -> Self { self } } fn main() {}");
    assert_eq!(
        error("fn f() -> Self { 1 } fn main() {}"),
        (
            "'Self' can only be used in a trait or an impl".into(),
            "Self".into()
        )
    );
    assert_eq!(
        error("struct P {} impl P { fn f(self) -> Self<int> { self } } fn main() {}").0,
        "'Self' takes no type arguments"
    );
}

// ---- Sized integers ---------------------------------------------------------

#[test]
fn integer_literals_take_the_type_they_are_used_as() {
    ok("fn main() -> u8 { let a: u8 = 200; a + 55 }");
    ok("fn f(b: u8) -> u8 { b }\nfn main() -> u8 { f(7) | 0x80 }");
    ok("fn main() -> List<u16> { [1, 2, 65535] }");
    ok("fn main() -> u64 { 18446744073709551615 }");
    ok("fn main() -> i8 { -128 }");
    ok("fn main() -> int { -9223372036854775808 }");
    ok("fn main() -> Option<u32> { Some(1) }");
    ok("fn main() -> bool { let a: i16 = 5; a < 10 && a == 5 && -a < 0 }");
    ok("fn main() -> str { let a: u8 = 5; match a { 0 => \"none\", 5 | 6 => \"some\", _ => \"many\" } }");
    // One that nothing gives another type is an int, by the end of its `let`.
    ok("fn main() -> int { let n = 5; n }");
    ok("fn main() -> int { 2.pow(10) + 5.max(3) }");
    ok("fn main() -> str { \"{5}\" + 5.to_str() }");
    assert_eq!(
        error("fn main() -> u8 { let n = 5; n }"),
        (
            "mismatched types: function 'main' is declared to return u8, but this is int".into(),
            "n".into()
        )
    );
}

#[test]
fn integer_literals_must_fit_their_type() {
    for (src, message, text, range) in [
        (
            "let a: u8 = 256;",
            "256 does not fit in u8",
            "256",
            "0 to 255",
        ),
        ("let a: u8 = -1;", "-1 does not fit in u8", "-1", "0 to 255"),
        (
            "let a: i8 = 128;",
            "128 does not fit in i8",
            "128",
            "-128 to 127",
        ),
        (
            "let a: u16 = 1; let b = a + 70000;",
            "70000 does not fit in u16",
            "70000",
            "0 to 65535",
        ),
        (
            "let a = 9223372036854775808;",
            "9223372036854775808 does not fit in int",
            "9223372036854775808",
            "-9223372036854775808 to 9223372036854775807",
        ),
        (
            "let a: u8 = 1; match a { 300 => {} _ => {} }",
            "300 does not fit in u8",
            "300",
            "0 to 255",
        ),
    ] {
        let src = format!("fn main() {{ {src} }}");
        assert_eq!(error(&src), (message.to_string(), text.to_string()));
        let name = message.rsplit(' ').next().unwrap();
        assert_eq!(help(&src), format!("{name} values are from {range}"));
    }
}

#[test]
fn integer_types_are_not_converted_automatically() {
    assert_eq!(
        error("fn main() -> int { let a: u8 = 1; let b = 2; a + b }"),
        ("cannot apply '+' to u8 and int".into(), "a + b".into())
    );
    assert_eq!(
        error("fn main() { let a: u8 = 1; let b: u16 = a; }").0,
        "mismatched types: 'b' is declared as u16 but was given u8"
    );
    assert_eq!(
        error("fn main() -> u32 { let a: u32 = 1; let b: u8 = 1; a << b }").0,
        "cannot apply '<<' to u32 and u8"
    );
    assert_eq!(
        error("fn main() -> float { let a: u8 = 1; a }").0,
        "mismatched types: function 'main' is declared to return float, but this is u8"
    );
    let notes = |src: &str| check(src).unwrap_err()[0].notes.clone();
    assert_eq!(
        notes("fn main() { let a: u8 = 1; let b: u16 = a; }"),
        ["u16 and u8 are not converted automatically: convert one with a method such as `to_u16()`"]
    );
    // The conversions are methods.
    ok("fn main() -> u16 { let a: u8 = 1; a.to_u16() + 300.to_u16() }");
    ok("fn main() -> Option<u8> { 300.try_to_u8() }");
    ok("fn main() -> u8 { 300.wrap_to_u8().wrapping_add(1) }");
    ok("fn main() -> float { let a: u64 = 1; a.to_float() }");
    ok("fn main() -> i32 { i32::max_value().min(3).clamp(1, 2).abs().pow(2) }");
    // One that always fits has no `try_` or `wrap_` form.
    assert_eq!(
        error("fn main() { let a: u8 = 1; a.try_to_u16(); }").0,
        "u8 has no method 'try_to_u16'"
    );
}

#[test]
fn unsigned_integers_cant_be_negated() {
    assert_eq!(
        error("fn main() -> u8 { let a: u8 = 1; -a }"),
        (
            "cannot apply '-' to u8, which is never negative".into(),
            "-a".into()
        )
    );
    assert_eq!(
        help("fn main() -> u64 { let a: u64 = 1; -a }"),
        "convert it to a signed type first, such as with `to_int()`"
    );
    assert_eq!(
        error("fn main() { let a: u8 = 1; a.abs(); }").0,
        "u8 has no method 'abs'"
    );
}

#[test]
fn there_is_no_i64() {
    assert_eq!(
        error("fn main() { let a: i64 = 1; }"),
        ("cannot find type 'i64'".into(), "i64".into())
    );
    assert_eq!(
        help("fn main() { let a: i64 = 1; }"),
        "the 64-bit signed integer type is `int`"
    );
    assert_eq!(
        error("struct u8 { x: int }\nfn main() {}").0,
        "'u8' is a built-in type, so it can't be redefined"
    );
}

#[test]
fn sized_integers_have_the_built_in_traits() {
    ok("fn same<T: Hash + Ord>(a: T, b: T) -> bool { a == b }
        fn main() -> bool {
            let a: u8 = 1;
            let big: u64 = 5;
            [a, 2].sort() == [1, 2] && same(big, 5) && a.compare(2) == Ordering::Less
        }");
}

#[test]
fn constants_are_constant_expressions() {
    ok("struct P { x: int, y: int }
        enum E { A(int), B }
        const N: int = 1 + 2 * 3;
        const M: int = N << 2;
        const S: str = \"hi\";
        const L: List<int> = [N, M];
        const T: (int, str) = (N, S);
        const PT: P = P { x: N, y: 0 };
        const PU: P = P { y: 1, ..PT };
        const X: int = PT.x + L[0] + T.0;
        const V: E = E::A(N);
        const W: E = E::B;
        const O: Option<int> = Some(N);
        const R: Result<int, str> = Err(S);
        fn main() -> int { const K = N + X; const J: List<int> = [K]; K + J[0] }");
    // Top-level constants can be used before they are defined, and by each other.
    ok("const A: int = B + 1; const B: int = 2; fn main() -> int { A }");
}

#[test]
fn a_constant_cannot_be_assigned_to() {
    let (msg, at) = error("const N: int = 1; fn main() { N = 2; }");
    assert_eq!(msg, "cannot assign to 'N' because it is a constant");
    assert_eq!(at, "N = 2");
    let (msg, _) = error("fn main() { const N = 1; N = 2; }");
    assert_eq!(msg, "cannot assign to 'N' because it is a constant");
}

#[test]
fn a_constant_value_cannot_run_code_or_use_variables() {
    let cases = [
        (
            "fn f() -> int { 1 } const N: int = f();",
            "it calls a function",
            "f()",
        ),
        (
            "fn f() -> int { 1 } const N: () -> int = f;",
            "'f' is a function",
            "f",
        ),
        (
            "const N: () -> int = fn() { 1 };",
            "it is a closure",
            "fn() { 1 }",
        ),
        (
            "const N: int = if true { 1 } else { 2 };",
            "it is an `if`",
            "if true { 1 } else { 2 }",
        ),
        (
            "const N: str = \"{1}\";",
            "a value in a template string is turned into text by calling its `to_str`",
            "1",
        ),
        (
            "const N: str = 1.to_str();",
            "it calls a function",
            "1.to_str()",
        ),
    ];
    for (src, why, at) in cases {
        let (msg, text) = error(&format!("{src} fn main() {{}}"));
        assert_eq!(
            msg,
            format!("the value of constant 'N' must be a constant expression, but {why}")
        );
        assert_eq!(text, at);
    }
    let (msg, at) = error("fn main() { var v = 1; const N = v + 1; }");
    assert_eq!(
        msg,
        "the value of constant 'N' must be a constant expression, but 'v' is a `var`, which can change"
    );
    assert_eq!(at, "v");
    let (msg, _) = error("fn main() { let v = 1; const N = v; }");
    assert!(
        msg.ends_with("but 'v' is a variable, not a constant"),
        "{msg}"
    );
    let (msg, _) = error("fn f(p: int) { const N = p; } fn main() {}");
    assert!(msg.ends_with("but 'p' is a parameter"), "{msg}");
    let (msg, _) = error("fn main() { for i in 0..3 { const N = i; } }");
    assert!(
        msg.ends_with("but 'i' is bound when the program runs"),
        "{msg}"
    );
    // A local constant can use a top-level one and another local one.
    ok("const A: int = 1; fn main() -> int { const B = A + 1; const C = B * 2; C }");
}

#[test]
fn constants_cannot_be_defined_in_terms_of_themselves() {
    let (msg, at) = error("const N: int = N + 1; fn main() {}");
    assert_eq!(msg, "constant 'N' is defined in terms of itself");
    assert_eq!(at, "N");
    let (msg, _) = error("const A: int = B; const B: int = C; const C: int = A; fn main() {}");
    assert_eq!(
        msg,
        "constants are defined in terms of each other: 'A' uses 'B' uses 'C' uses 'A'"
    );
    // Inside a function, a constant's name isn't in scope in its own value.
    let (msg, _) = error("fn main() { const N = N + 1; }");
    assert!(msg.contains("'N'"), "{msg}");
}

#[test]
fn top_level_constants_are_typed() {
    let (msg, _) = error("const N = 1; fn main() {}");
    assert_eq!(msg, "constant 'N' needs a type annotation");
    assert_eq!(
        help("const N = 1; fn main() {}"),
        "add a type: `const N: int = ...;`"
    );
    let (msg, at) = error("const N: str = 1; fn main() {}");
    assert_eq!(
        msg,
        "mismatched types: 'N' is declared as str but was given int"
    );
    assert_eq!(at, "1");
    let (msg, _) = error("const N: int = 1; fn N() {} fn main() {}");
    assert_eq!(
        msg,
        "'N' is defined more than once, as a function and a constant"
    );
    let (msg, _) = error("const N: int = 1; const N: int = 2; fn main() {}");
    assert_eq!(msg, "constant 'N' is defined more than once");
}
