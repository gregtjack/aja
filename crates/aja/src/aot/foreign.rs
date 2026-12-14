//! Generate C calls against real headers. In particular, a struct argument
//! is built by field name, never by assuming the layout of an Aja value.
use crate::ast::{
    types::{IntKind, Type},
    Program, Variable,
};
use aja_runtime::meta::ResultPart;
use std::{fmt::Write, sync::Arc};

pub(crate) struct Binding {
    pub slot: u32,
    pub result: Vec<ResultPart>,
    pub direct: Option<Arc<Direct>>,
    header: String,
    body: String,
}

/// The direct bridge uses only full-width ABI scalars. The C compiler still
/// handles narrowing, struct layout, and the actual library calling convention.
#[derive(Clone, Copy, PartialEq)]
pub enum Kind {
    Int,
    UInt,
    Float,
    /// An `f32`, which crosses the direct bridge as a `double`, holding it
    /// exactly, and is narrowed for the C call.
    F32,
    Bool,
    Str,
    Struct,
    /// An `Array`: in the flattened parameters, a pointer to its elements'
    /// leaves, followed by an `Int`, their number.
    Array,
    Void,
}

impl Kind {
    fn of(t: &Type) -> Self {
        match t {
            Type::Int(IntKind::U64) => Self::UInt,
            Type::Int(_) => Self::Int,
            Type::Bool => Self::Bool,
            Type::Float => Self::Float,
            Type::F32 => Self::F32,
            Type::String => Self::Str,
            Type::Named(name, ..) if name == "Array" => Self::Array,
            Type::Named(..) => Self::Struct,
            Type::Void => Self::Void,
            _ => unreachable!("checked C binding"),
        }
    }

    fn c_type(self) -> &'static str {
        match self {
            Self::Int | Self::Bool => "int64_t",
            Self::UInt => "uint64_t",
            Self::Float | Self::F32 => "double",
            Self::Str => "const char *",
            Self::Array => "const AjaWord *",
            Self::Void | Self::Struct => "void",
        }
    }

    fn member(self) -> char {
        match self {
            Self::UInt => 'u',
            Self::Float | Self::F32 => 'f',
            Self::Str => 's',
            Self::Array => 'a',
            Self::Int | Self::Bool => 'i',
            _ => unreachable!("a word holds a scalar"),
        }
    }
}

pub struct Input {
    pub kind: Kind,
    pub fields: Vec<Input>,
}

pub struct Direct {
    pub args: Vec<Input>,
    /// In exactly the order used to declare the C parameters.
    pub params: Vec<Kind>,
    pub result: Kind,
    pub output_words: usize,
}

/// Bound native signatures and scratch space. Larger or indirect calls
/// still have the uniform word-array bridge.
const MAX_DIRECT_WORDS: usize = 32;

// The union members and result tags agree with `aja_runtime::foreign`.
fn scalar(t: &Type) -> (&'static str, char) {
    match t {
        Type::Int(k) => (
            match k {
                IntKind::I8 => "int8_t",
                IntKind::I16 => "int16_t",
                IntKind::I32 => "int32_t",
                IntKind::Int => "int64_t",
                IntKind::U8 => "uint8_t",
                IntKind::U16 => "uint16_t",
                IntKind::U32 => "uint32_t",
                IntKind::U64 => "uint64_t",
            },
            if *k == IntKind::U64 { 'u' } else { 'i' },
        ),
        Type::Bool => ("_Bool", 'i'),
        Type::Float => ("double", 'f'),
        Type::F32 => ("float", 'f'),
        Type::String => ("const char *", 's'),
        _ => unreachable!("checked C scalar"),
    }
}

/// The tag a scalar result of type `t` is returned with: its word's member,
/// except for a `bool` (`b`) and an `f32` (`g`, in the `f` member).
fn result_tag(t: &Type) -> char {
    match t {
        Type::Bool => 'b',
        Type::F32 => 'g',
        t => scalar(t).1,
    }
}

/// The C type of an `Array`'s elements of type `t`.
fn c_type_of(t: &Type) -> String {
    match t {
        Type::Named(id, _, _) => id.rsplit("::").next().unwrap().to_string(),
        t => scalar(t).0.to_string(),
    }
}

/// How many scalar leaves a value of type `t` has.
fn leaves(t: &Type, program: &Program) -> usize {
    match t {
        Type::Named(id, _, _) => program
            .c_fields(id)
            .expect("checked C struct")
            .iter()
            .map(|f| leaves(&f.t, program))
            .sum(),
        _ => 1,
    }
}

/// A C initializer for a value of type `t` from the leaves `aja_w[*next]`
/// on: one element of an `Array`.
fn element(t: &Type, program: &Program, next: &mut usize) -> String {
    if let Type::Named(id, _, _) = t {
        let fields = program.c_fields(id).expect("checked C struct");
        let init = fields
            .iter()
            .map(|f| format!(".{} = {}", f.name, element(&f.t, program, next)))
            .collect::<Vec<_>>()
            .join(", ");
        return format!("{{{init}}}");
    }
    let (ty, member) = scalar(t);
    let i = *next;
    *next += 1;
    format!("({ty})aja_w[{i}].{member}")
}

/// What a C call needs around it: the arrays its `Array` arguments are
/// copied into, field by field, and freeing them afterwards.
#[derive(Default)]
struct Around {
    setup: String,
    cleanup: String,
}

fn input(
    t: &Type,
    program: &Program,
    params: &mut Vec<Kind>,
    plan: &mut Vec<Input>,
    direct: bool,
    around: &mut Around,
) -> String {
    let kind = Kind::of(t);
    plan.push(Input {
        kind,
        fields: Vec::new(),
    });
    if let (Kind::Array, Type::Named(_, args, _)) = (kind, t) {
        let item = &args[0];
        let n = params.len();
        params.push(Kind::Array);
        params.push(Kind::Int);
        let (ptr, count) = if direct {
            (format!("aja_arg_{n}"), format!("aja_arg_{}", n + 1))
        } else {
            (format!("aja_in[{n}].a"), format!("aja_in[{}].i", n + 1))
        };
        let ty = c_type_of(item);
        let init = element(item, program, &mut 0);
        let init = match item {
            Type::Named(..) => format!("({ty}){init}"),
            _ => init,
        };
        let stride = leaves(item, program);
        writeln!(
            around.setup,
            "  size_t aja_len_{n} = (size_t){count};\n  \
             {ty} *aja_arr_{n} = malloc(aja_len_{n} ? aja_len_{n} * sizeof({ty}) : 1);\n  \
             if (!aja_arr_{n}) abort();\n  \
             for (size_t aja_i = 0; aja_i < aja_len_{n}; aja_i++) {{\n    \
             const AjaWord *aja_w = {ptr} + aja_i * {stride};\n    \
             aja_arr_{n}[aja_i] = {init};\n  }}"
        )
        .unwrap();
        writeln!(around.cleanup, "  free(aja_arr_{n});").unwrap();
        return format!("aja_arr_{n}");
    }
    if let Type::Named(id, _, _) = t {
        let fields = program.c_fields(id).expect("checked C struct");
        let children = &mut plan.last_mut().unwrap().fields;
        let init = fields
            .iter()
            .map(|f| {
                format!(
                    ".{} = {}",
                    f.name,
                    input(&f.t, program, params, children, direct, around)
                )
            })
            .collect::<Vec<_>>()
            .join(", ");
        // The enclosing field provides the type for nested initializers.
        return format!("{{{init}}}");
    }
    let (ty, member) = scalar(t);
    let n = params.len();
    params.push(kind);
    if direct {
        format!("({ty})aja_arg_{n}")
    } else {
        format!("({ty})aja_in[{n}].{member}")
    }
}

/// Generate the field reads and their reconstruction plan in the same walk.
/// The C result is evaluated once, even when several fields are selected.
#[derive(Default)]
struct Output {
    parts: Vec<ResultPart>,
    words: usize,
    code: String,
}

impl Output {
    fn field(&mut self, program: &Program, t: &Type, path: &str) {
        if let Type::Named(id, _, _) = t {
            let fields = program.c_fields(id).expect("checked C struct");
            self.parts.push(ResultPart::Struct {
                name: id.to_string(),
                fields: fields.iter().map(|f| f.name.to_string()).collect(),
            });
            for f in fields {
                self.field(program, &f.t, &format!("{path}.{}", f.name));
            }
        } else {
            let (ty, member) = scalar(t);
            let tag = result_tag(t) as u8;
            self.parts.push(ResultPart::Scalar(tag));
            let i = self.words;
            writeln!(
                self.code,
                "  {ty} aja_field_{i} = {path}; aja_out[{i}].{member} = aja_field_{i};"
            )
            .unwrap();
            self.words += 1;
        }
    }
}

impl Binding {
    pub fn new(
        slot: u32,
        header: &str,
        name: &str,
        params: &[Variable],
        result: Option<&Type>,
        program: &Program,
    ) -> Self {
        let mut output = Output::default();
        if let Some(t @ Type::Named(..)) = result {
            output.field(program, t, "aja_result");
        }
        let kind = result.map_or(Kind::Void, Kind::of);
        let symbol = name.rsplit("::").next().unwrap();
        let make_call = |direct| {
            let mut flat = Vec::new();
            let mut plan = Vec::new();
            let mut around = Around::default();
            let args = params
                .iter()
                .map(|p| {
                    let t = p.t.as_ref().unwrap();
                    let value = input(t, program, &mut flat, &mut plan, direct, &mut around);
                    match t {
                        Type::Named(id, _, _) if id != "Array" => {
                            format!("({}){value}", id.rsplit("::").next().unwrap())
                        }
                        _ => value,
                    }
                })
                .collect::<Vec<_>>()
                .join(", ");
            (format!("{symbol}({args})"), flat, plan, around)
        };
        let (mut call, flat, plan, around) = make_call(true);
        let n = flat.len();
        let mut body = String::new();
        let direct = if n <= MAX_DIRECT_WORDS && output.words <= MAX_DIRECT_WORDS {
            let mut decl = Vec::new();
            let mut forwarded = Vec::new();
            if kind == Kind::Struct {
                decl.push("AjaWord *aja_out".into());
                forwarded.push("aja_out".into());
            }
            for (i, k) in flat.iter().enumerate() {
                decl.push(format!("{} aja_arg_{i}", k.c_type()));
                forwarded.push(format!("aja_in[{i}].{}", k.member()));
            }
            if decl.is_empty() {
                decl.push("void".into());
            }
            writeln!(
                body,
                "{} aja_direct_{slot}({}) {{",
                kind.c_type(),
                decl.join(", ")
            )
            .unwrap();
            body.push_str(&around.setup);
            match result {
                None | Some(Type::Void) => {
                    writeln!(body, "  {call};").unwrap();
                    body.push_str(&around.cleanup);
                }
                Some(Type::Named(id, _, _)) => {
                    let ty = id.rsplit("::").next().unwrap();
                    writeln!(body, "  {ty} aja_result = {call};").unwrap();
                    body.push_str(&around.cleanup);
                    body.push_str(&output.code);
                }
                Some(t) => {
                    writeln!(body, "  {} aja_result = {call};", scalar(t).0).unwrap();
                    body.push_str(&around.cleanup);
                    body.push_str("  return aja_result;\n");
                }
            }
            body.push_str("}\n");
            call = format!("aja_direct_{slot}({})", forwarded.join(", "));
            Some(Arc::new(Direct {
                args: plan,
                params: flat,
                result: kind,
                output_words: output.words,
            }))
        } else {
            None
        };
        // Without a direct bridge to forward to, the uniform one copies the
        // arrays itself.
        let around = match direct {
            Some(_) => Around::default(),
            None => {
                let (indirect, _, _, around) = make_call(false);
                call = indirect;
                around
            }
        };
        let (setup, cleanup) = (&around.setup, &around.cleanup);
        let generic = match result {
            None | Some(Type::Void) => format!("{call};\n{cleanup}  return 'v';"),
            Some(Type::Named(..)) if direct.is_some() => format!(
                "if (aja_capacity < {}) return 0;\n  {call}; return 'd';",
                output.words
            ),
            Some(Type::Named(id, _, _)) => {
                let ty = id.rsplit("::").next().unwrap();
                format!("if (aja_capacity < {}) return 0;\n  {ty} aja_result = {call};\n{cleanup}{}  return 'd';", output.words, output.code)
            }
            Some(t) => {
                let (ty, member) = scalar(t);
                let tag = result_tag(t);
                format!("{ty} aja_result = {call};\n{cleanup}  aja_out->{member} = aja_result; return '{tag}';")
            }
        };
        writeln!(body,"uint32_t aja_bridge_{slot}(const AjaWord *aja_in, size_t aja_count, AjaWord *aja_out, size_t aja_capacity) {{\n  if (aja_count != {n}) return 0;\n{setup}  {generic}\n}}").unwrap();
        Self {
            slot,
            direct,
            result: output.parts,
            header: header.into(),
            body,
        }
    }
}

pub fn source(bindings: &[Binding]) -> String {
    let mut c = String::from("#include <stdint.h>\n#include <stddef.h>\n#include <stdlib.h>\n");
    let mut headers = std::collections::HashSet::new();
    for b in bindings {
        if headers.insert(&b.header) {
            if let Some(adapter) = crate::stdlib::c_header(&b.header) {
                c.push_str(adapter);
                c.push('\n');
            } else {
                c.push_str(&format!("#include <{}>\n", b.header));
            }
        }
    }
    c.push_str("typedef union AjaWord { int64_t i; uint64_t u; double f; const char *s; const union AjaWord *a; } AjaWord;\n");
    for b in bindings {
        c.push_str(&b.body);
    }
    c
}
