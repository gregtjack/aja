//! Compiles the type-checked AST to bytecode.
//!
//! The compiler trusts the type checker: it does no type checks of its own,
//! and it uses the checker's [`Types`] to pick typed instructions.
//!
//! Registers are allocated like a stack. Locals take the next free register
//! when they are declared and give it back when their block ends; temporaries
//! sit above the locals and are given back as soon as the expression that
//! needed them is done. A call puts the callee and its arguments in the
//! topmost registers, so the callee's register window can start right there.
//!
//! A closure copies the variables it captures when it is made. That is
//! enough for every variable but a `var`, which can change: a `var` that
//! some closure captures lives in a cell instead of directly in its register
//! (see [`captured_locals`]), and closures copy the cell, so that the
//! declaring function and every closure that captured it share one variable.
//!
//! A `match` compiles to a test of each arm in turn: the arm's pattern
//! compiles to checks that jump to the next arm on failure, and to moves
//! that put the parts it binds into new locals.

use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};

use crate::{
    ast::{
        types::{IntKind, Type},
        Arm, Definition, Expr, Expression, FieldInit, Id, LetKind, Method, Op1, Op2, Pattern,
        PatternKind, Program, Span, Statement, TemplatePart, Variable,
    },
    builtins::BUILTINS,
    check::{self, OperandType, TryOn, Types},
    diagnostic::Diagnostic,
    prelude,
};

use super::bytecode::{
    Capture, FOp, FieldKind, Layout, Leaf, Literals, Op, Packing, Proto, Reg, UOp,
};
use aja_runtime::rt;

/// The global names and their slots. It persists across REPL inputs, so a
/// later input can use what an earlier one defined.
#[derive(Debug, Clone)]
pub struct Compiler {
    globals: HashMap<Id, u32>,
    /// The values of top-level constants, by name. A constant's value is a
    /// constant expression, which does nothing but make a value that is the
    /// same every time, so each use of a constant is compiled as its value.
    consts: HashMap<Id, Expr>,
    count: u32,
    /// The program's structs and enums, by name.
    data: HashMap<Id, DataDef>,
    /// The structs defined since their packings were last worked out (see
    /// [`Compiler::pack_structs`]).
    unpacked: Vec<Id>,
    /// The layout of the tuples with each number of values.
    tuples: HashMap<usize, Arc<Layout>>,
    /// Every string literal's number.
    literals: HashMap<Box<str>, u32>,
    /// The literals numbered since the last unit was finished.
    new_literals: Literals,
    /// Functions compiled ahead of the next unit (the prelude's), to give
    /// the VM with it.
    new_functions: Vec<(u32, Arc<Proto>)>,
    /// Native functions declared since the last unit was finished, with
    /// their slots, for the VM to define.
    new_natives: Vec<(u32, Id)>,
    /// The first thing in the unit being compiled that the bytecode can't
    /// express, if any: what was compiled is then not for running.
    error: Option<Diagnostic>,
}

/// How a struct or enum is laid out at runtime.
#[derive(Debug, Clone)]
enum DataDef {
    Struct {
        layout: Arc<Layout>,
        fields: Vec<Id>,
        /// The fields' types, until the struct's packing is worked out:
        /// `None` once it has been, and for a generic or native struct,
        /// whose fields' types aren't known.
        types: Option<Vec<Type>>,
    },
    /// Each variant's name and layout, in declaration order (the variant's
    /// tag is its index).
    Enum { variants: Vec<(Id, Arc<Layout>)> },
}

/// A compiled program: its top-level functions with the global slot each
/// belongs in, the slot of `main`, and its string literals.
pub struct Compiled {
    pub functions: Vec<(u32, Arc<Proto>)>,
    /// The slot of `main`, which only a program compiled for its tests
    /// (by [`Compiler::tests`]) can be without.
    pub main: Option<u32>,
    /// Where `main` is named, if it returns a `Result`: an `Err` from it
    /// is then an error.
    pub main_result: Option<Span>,
    pub literals: Literals,
    /// The native functions, with the global slot each belongs in.
    pub natives: Vec<(u32, Id)>,
    pub(crate) foreign: Vec<crate::aot::foreign::Binding>,
    /// The layout of every struct, which C functions' struct results are
    /// made with.
    pub(crate) structs: Vec<Arc<Layout>>,
    /// The files of the standard library, which messages about where the
    /// program is look past, to the program's own code.
    pub library: Vec<crate::ast::Source>,
    /// Its tests, in the order they are defined in.
    pub tests: Vec<Test>,
}

/// A test, `test "name" { ... }`, compiled as a function that takes no
/// arguments.
#[derive(Debug, Clone)]
pub struct Test {
    /// The module it is in, `geo::shapes`, or `""` for the file being run.
    pub module: String,
    pub name: String,
    /// Its function's global slot.
    pub slot: u32,
    /// Where `test "name"` is written.
    pub span: Span,
    /// Whether it returns a `Result`, whose `Err` fails it.
    pub returns_result: bool,
}

/// A compiled REPL input: a function that takes no arguments, and the string
/// literals it introduced.
pub struct ReplInput {
    pub proto: Arc<Proto>,
    pub literals: Literals,
    /// Functions to define first, with their global slots: the prelude's,
    /// with the first input.
    pub functions: Vec<(u32, Arc<Proto>)>,
    /// Likewise for native functions.
    pub natives: Vec<(u32, Id)>,
}

impl Default for Compiler {
    fn default() -> Self {
        Self::new()
    }
}

impl Compiler {
    /// A compiler that knows the built-ins, in the slots the VM puts them.
    pub fn new() -> Self {
        let mut compiler = Compiler {
            globals: HashMap::new(),
            consts: HashMap::new(),
            count: 0,
            data: HashMap::new(),
            unpacked: Vec::new(),
            tuples: HashMap::new(),
            literals: HashMap::new(),
            new_literals: Vec::new(),
            new_functions: Vec::new(),
            new_natives: Vec::new(),
            error: None,
        };
        for b in BUILTINS {
            compiler.define_global(b.name.into());
        }
        // The prelude, checked on its own, is compiled once; its functions
        // go to the VM with the first program or REPL input.
        let prelude = prelude::definitions();
        let types = check::check_prelude();
        for def in &prelude {
            compiler.define_data(def);
        }
        compiler.pack_structs();
        let methods = compiler.declare_methods(&prelude);
        let methods = compiler.natives(methods);
        let functions = compiler.compile_methods(methods, &types);
        compiler.new_functions = functions;
        compiler
    }

    /// Give the native functions slots in `methods` to the VM, and return
    /// the rest to compile.
    fn natives<'d>(&mut self, methods: Vec<(u32, Id, &'d Method)>) -> Vec<(u32, Id, &'d Method)> {
        let (native, compiled): (Vec<_>, Vec<_>) =
            methods.into_iter().partition(|(_, _, m)| m.native);
        self.new_natives
            .extend(native.into_iter().map(|(slot, global, _)| (slot, global)));
        compiled
    }

    /// Give every function in the impls of `defs` a global slot, named like
    /// `Point::norm`, returning them to compile.
    fn declare_methods<'d>(&mut self, defs: &'d [Definition]) -> Vec<(u32, Id, &'d Method)> {
        let mut methods = Vec::new();
        for def in defs {
            let Definition::Impl {
                target,
                methods: ms,
                ..
            } = def
            else {
                continue;
            };
            // `Point` for `impl Point`, `str` for `impl str` (in the prelude).
            let type_name = match target {
                Type::Named(name, ..) => name.clone(),
                Type::Int(_) | Type::Float | Type::F32 | Type::Bool | Type::String => {
                    target.to_string().into()
                }
                _ => continue,
            };
            for m in ms {
                let global: Id = format!("{type_name}::{}", m.name).into();
                let slot = self.define_global(global.clone());
                methods.push((slot, global, m));
            }
        }
        methods
    }

    /// Compile functions from impls. A method is a function whose first
    /// parameter is `self`.
    fn compile_methods(
        &mut self,
        methods: Vec<(u32, Id, &Method)>,
        types: &Types,
    ) -> Vec<(u32, Arc<Proto>)> {
        methods
            .into_iter()
            .map(|(slot, global, m)| {
                let captured = captured_locals(&m.params, &m.body, false);
                let mut fc = FnCompiler::new(self, types, &captured, false);
                let proto = fc.function(
                    Some(global),
                    &m.params,
                    m.rtype.as_ref(),
                    &m.body,
                    m.name_span,
                );
                (slot, Arc::new(proto))
            })
            .collect()
    }

    /// Record the layout of a struct or enum definition.
    fn define_data(&mut self, def: &Definition) {
        match def {
            Definition::Struct {
                name,
                fields: defs,
                type_params,
                native,
                ..
            } => {
                let fields: Vec<Id> = defs.iter().map(|f| f.name.clone()).collect();
                let layout = Arc::new(Layout {
                    name: name.to_string(),
                    tag: 0,
                    fields: Some(fields.clone()),
                    packing: None,
                    inline_id: Default::default(),
                });
                let types = (type_params.is_empty() && !native)
                    .then(|| defs.iter().map(|f| f.t.clone()).collect());
                self.data.insert(
                    name.clone(),
                    DataDef::Struct {
                        layout,
                        fields,
                        types,
                    },
                );
                self.unpacked.push(name.clone());
            }
            Definition::Enum { name, variants, .. } => {
                let variants = variants
                    .iter()
                    .enumerate()
                    .map(|(tag, v)| {
                        let layout = Arc::new(Layout {
                            // As written in source: `Some`, `Shape::Circle`.
                            name: prelude::variant_display(name, &v.name),
                            tag: tag as u32,
                            fields: None,
                            packing: None,
                            inline_id: Default::default(),
                        });
                        (v.name.clone(), layout)
                    })
                    .collect();
                self.data.insert(name.clone(), DataDef::Enum { variants });
            }
            Definition::Function { .. }
            | Definition::Const { .. }
            | Definition::Impl { .. }
            | Definition::Trait { .. } => {}
        }
    }

    /// Work out the packing of each struct defined since this was last
    /// done, before any code that makes or reads one is compiled: a
    /// struct whose fields are all scalars or packed structs, and fit in a
    /// register, is packed (see [`Packing`]).
    fn pack_structs(&mut self) {
        for name in std::mem::take(&mut self.unpacked) {
            self.pack_struct(&name, &mut HashSet::new());
        }
    }

    /// The layout of the struct `name`, which is packed if it can be.
    fn pack_struct(&mut self, name: &Id, visiting: &mut HashSet<Id>) -> Option<Arc<Layout>> {
        let Some(DataDef::Struct { layout, types, .. }) = self.data.get_mut(name) else {
            return None;
        };
        let Some(types) = types.take() else {
            return Some(layout.clone());
        };
        // A struct can't hold itself; leave a cycle (an error the checker
        // reports) unpacked.
        visiting.insert(name.clone());
        let kinds = types
            .iter()
            .map(|t| self.field_kind(t, visiting))
            .collect::<Option<Vec<_>>>();
        visiting.remove(name);
        let Some(DataDef::Struct { layout, fields, .. }) = self.data.get_mut(name) else {
            unreachable!()
        };
        if let Some(packing) = kinds.and_then(Packing::new) {
            *layout = Arc::new(Layout {
                name: layout.name.clone(),
                tag: 0,
                fields: Some(fields.clone()),
                packing: Some(packing),
                inline_id: Default::default(),
            });
        }
        Some(layout.clone())
    }

    /// What a packed struct's field of type `t` holds, if it can be packed.
    fn field_kind(&mut self, t: &Type, visiting: &mut HashSet<Id>) -> Option<FieldKind> {
        Some(FieldKind::Leaf(match t {
            Type::Int(IntKind::U64) => Leaf::UInt,
            Type::Int(kind) => Leaf::Int {
                bits: kind.bits(),
                signed: kind.signed(),
            },
            Type::Float => Leaf::Float,
            Type::F32 => Leaf::F32,
            Type::Bool => Leaf::Bool,
            Type::Named(name, args, _) if args.is_empty() && !visiting.contains(name) => {
                let layout = self.pack_struct(name, visiting)?;
                layout.packing.as_ref()?;
                return Some(FieldKind::Struct(layout));
            }
            _ => return None,
        }))
    }

    /// The layout of every struct, packed or not.
    fn struct_layouts(&self) -> Vec<Arc<Layout>> {
        self.data
            .values()
            .filter_map(|d| match d {
                DataDef::Struct { layout, .. } => Some(layout.clone()),
                DataDef::Enum { .. } => None,
            })
            .collect()
    }

    /// The layout of tuples of `n` values: shown as `(a, b)`, with no name.
    fn tuple_layout(&mut self, n: usize) -> Arc<Layout> {
        self.tuples
            .entry(n)
            .or_insert_with(|| {
                Arc::new(Layout {
                    name: String::new(),
                    tag: 0,
                    fields: None,
                    packing: None,
                    inline_id: Default::default(),
                })
            })
            .clone()
    }

    fn define_global(&mut self, name: Id) -> u32 {
        let slot = self.count;
        self.count += 1;
        self.globals.insert(name, slot);
        slot
    }

    /// The number of the string literal `s`.
    fn literal(&mut self, s: &str) -> u32 {
        if let Some(&n) = self.literals.get(s) {
            return n;
        }
        let n = u32::try_from(self.literals.len()).expect("too many string literals");
        self.literals.insert(s.into(), n);
        self.new_literals.push((n, s.into()));
        n
    }

    /// Compile a program to run: it must have a `main`.
    pub fn program(&mut self, program: &Program, types: &Types) -> Result<Compiled, Diagnostic> {
        let compiled = self.compile(program, types)?;
        if compiled.main.is_none() {
            return Err(Diagnostic::new(
                "no 'main' function found; add `fn main() { ... }` as the entry point",
            ));
        }
        Ok(compiled)
    }

    /// Compile a program for its tests, which it needn't have a `main` for.
    pub fn tests(&mut self, program: &Program, types: &Types) -> Result<Compiled, Diagnostic> {
        self.compile(program, types)
    }

    fn compile(&mut self, program: &Program, types: &Types) -> Result<Compiled, Diagnostic> {
        // Give every function a slot first, so bodies can refer to functions
        // defined later in the file.
        let mut fns = Vec::new();
        let mut foreign = Vec::new();
        for def in &program.definitions {
            match def {
                Definition::Function {
                    name,
                    name_span,
                    params,
                    body,
                    rtype,
                    // Values have one representation whatever their type, so
                    // a generic function compiles once, like any other.
                    type_params: _,
                    public: _,
                    native,
                    header,
                } => {
                    let slot = self.define_global(name.clone());
                    if let Some(header) = header {
                        foreign.push(crate::aot::foreign::Binding::new(
                            slot,
                            header,
                            name,
                            params,
                            rtype.as_ref(),
                            program,
                        ));
                    } else if *native {
                        self.new_natives.push((slot, name.clone()));
                    } else {
                        fns.push((slot, name, name_span, params, body, rtype));
                    }
                }
                Definition::Struct { .. } | Definition::Enum { .. } => self.define_data(def),
                Definition::Const { name, value, .. } => {
                    self.consts.insert(name.clone(), value.clone());
                }
                // A trait's methods are compiled in its impls.
                Definition::Impl { .. } | Definition::Trait { .. } => {}
            }
        }
        self.pack_structs();
        let methods = self.declare_methods(&program.definitions);
        let methods = self.natives(methods);

        let mut main = None;
        let mut main_result = None;
        let mut tests = Vec::new();
        let mut functions = Vec::new();
        for (slot, name, name_span, params, body, rtype) in fns {
            if let Some((module, test)) = crate::ast::test_of(name) {
                tests.push(Test {
                    module: module.to_string(),
                    name: test.to_string(),
                    slot,
                    span: *name_span,
                    returns_result: rtype.is_some(),
                });
            }
            if name == "main" {
                if !params.is_empty() {
                    return Err(Diagnostic::new("'main' cannot take parameters")
                        .with_span(name_span.start, name_span.end)
                        .with_help(Some("remove the parameters: `fn main() { ... }`".into())));
                }
                main = Some(slot);
                if matches!(rtype, Some(Type::Named(n, ..)) if n == "Result") {
                    main_result = Some(*name_span);
                }
            }
            let captured = captured_locals(params, body, false);
            let mut fc = FnCompiler::new(self, types, &captured, false);
            let proto = fc.function(Some(name.clone()), params, rtype.as_ref(), body, *name_span);
            functions.push((slot, Arc::new(proto)));
        }
        let methods = self.compile_methods(methods, types);
        functions.extend(methods);
        let mut all = std::mem::take(&mut self.new_functions);
        all.extend(functions);
        let functions = all;

        if let Some(error) = self.error.take() {
            return Err(error);
        }
        Ok(Compiled {
            functions,
            foreign,
            structs: self.struct_layouts(),
            main,
            main_result,
            literals: std::mem::take(&mut self.new_literals),
            natives: std::mem::take(&mut self.new_natives),
            library: Vec::new(),
            tests,
        })
    }

    /// Compile one REPL input as a function that takes no arguments and
    /// returns the input's value. Its top-level `let` defines a global.
    pub fn repl(
        &mut self,
        stmt: &Statement,
        types: &Types,
        span: Span,
    ) -> Result<ReplInput, Diagnostic> {
        let captured = captured_locals(&[], stmt, true);
        let mut fc = FnCompiler::new(self, types, &captured, true);
        let proto = Arc::new(fc.function(None, &[], None, stmt, span));
        if let Some(error) = self.error.take() {
            return Err(error);
        }
        Ok(ReplInput {
            proto,
            literals: std::mem::take(&mut self.new_literals),
            functions: std::mem::take(&mut self.new_functions),
            natives: std::mem::take(&mut self.new_natives),
        })
    }
}

/// `start` and `end` if `iter` is the range `start..end` (or
/// `Iter::range(start, end)`), which a `for` loop counts through directly.
fn range_bounds<'e>(iter: &'e Expr, types: &Types) -> Option<(&'e Expr, &'e Expr)> {
    let Expression::Call(callee, args) = &iter.kind else {
        return None;
    };
    match (types.function(callee), &args[..]) {
        (Some(f), [start, end]) if f == "Iter::range" => Some((start, end)),
        _ => None,
    }
}

/// Identifies a variable declaration (a parameter or `let`) by where its name
/// appears.
type DeclKey = (crate::ast::Source, u32, u32);

fn decl_key(v: &Variable) -> DeclKey {
    (v.span.start.source, v.span.start.pos, v.span.end.pos)
}

/// Where a name refers to.
enum Place {
    Local {
        reg: Reg,
        cell: bool,
    },
    Upvalue {
        index: u16,
        cell: bool,
    },
    Global(u32),
    /// A top-level constant, with its value.
    Const(Expr),
}

#[derive(Clone)]
struct Local {
    name: Id,
    reg: Reg,
    /// The register holds a cell, because the variable is a `var` that a
    /// closure captures.
    cell: bool,
}

/// A function being compiled.
struct FnState {
    code: Vec<Op>,
    spans: Vec<Span>,
    protos: Vec<Arc<Proto>>,
    layouts: Vec<Arc<Layout>>,
    captures: Vec<Capture>,
    call_names: HashMap<usize, Id>,
    /// For a closure bound by `let`, the name it is bound to, which refers
    /// to the closure itself inside it.
    itself: Option<Id>,
    /// Lexical scopes, innermost last.
    scopes: Vec<Vec<Local>>,
    /// The next free register.
    next: Reg,
    /// How many registers the function needs.
    max: Reg,
    /// The function's name or the whole closure, for instructions that have
    /// no expression of their own.
    span: Span,
    /// The loops being compiled, innermost last.
    loops: Vec<Loop>,
    /// The `defer`s of the blocks being compiled, in the order they were
    /// reached; each block's last. Leaving blocks runs theirs, last first.
    defers: Vec<Pending>,
    /// Ways out of a block run only the defers from here up: while deferred
    /// code is compiled, those around it are hidden from its own blocks.
    defer_floor: usize,
    /// The code of every `defer` in the function, by id.
    deferred: Vec<Deferred>,
    /// The deferred code pending from each instruction on, by id, where it
    /// changes: what a task cancelled there runs (see [`Proto::cleanups`]).
    pending_from: Vec<(usize, Vec<usize>)>,
    /// The instructions of deferred code compiled at the ways out of
    /// blocks (see [`Proto::deferred`]), nested ones too.
    deferred_code: Vec<(u32, u32)>,
}

/// A `defer` in a block being compiled.
struct Pending {
    /// Its code, in [`FnState::deferred`].
    id: usize,
    /// `scopes.len()` in the block the `defer` is in.
    depth: usize,
    /// Whether it is still to run at the instruction being compiled: not
    /// while the way out of a block that runs it is compiled.
    live: bool,
}

/// Code deferred until its block is left. It is compiled again at each way
/// out of the block, and once more for a task cancelled while it is
/// pending, seeing the names that were in scope at the `defer`.
#[derive(Clone)]
struct Deferred {
    body: Statement,
    /// The scopes at the `defer`, which its code is compiled in.
    scopes: Vec<Vec<Local>>,
    /// The first register free at the `defer`: every name it can see is in
    /// one below.
    mark: Reg,
}

/// A loop being compiled: where `continue` goes, and the jumps to patch.
struct Loop {
    /// `scopes.len()` around the loop's body: `break` and `continue` run
    /// the defers of blocks deeper than this.
    depth: usize,
    /// The start of the next iteration, if it is already known.
    next: Option<u32>,
    /// Jumps for `continue` to patch once `next` is known.
    continues: Vec<usize>,
    /// Jumps for `break` to patch to just after the loop.
    breaks: Vec<usize>,
}

struct FnCompiler<'a> {
    compiler: &'a mut Compiler,
    types: &'a Types,
    captured: &'a HashSet<DeclKey>,
    /// The function being compiled and the ones it is nested in, innermost last.
    fns: Vec<FnState>,
    /// Whether this is a REPL input.
    repl: bool,
    /// The name the next closure compiled is bound to by `let`, if any.
    let_name: Option<Id>,
    /// Whether the value of a top-level constant is being compiled, where
    /// it is used: its names are all top-level constants, whatever local
    /// names there are where it is used.
    in_const: bool,
}

impl<'a> FnCompiler<'a> {
    fn new(
        compiler: &'a mut Compiler,
        types: &'a Types,
        captured: &'a HashSet<DeclKey>,
        repl: bool,
    ) -> Self {
        FnCompiler {
            compiler,
            types,
            captured,
            fns: Vec::new(),
            repl,
            let_name: None,
            in_const: false,
        }
    }

    // ---- Functions -----------------------------------------------------------

    fn function(
        &mut self,
        name: Option<Id>,
        params: &[Variable],
        rtype: Option<&Type>,
        body: &Statement,
        span: Span,
    ) -> Proto {
        self.fns.push(FnState {
            code: Vec::new(),
            spans: Vec::new(),
            protos: Vec::new(),
            layouts: Vec::new(),
            captures: Vec::new(),
            call_names: HashMap::new(),
            itself: self.let_name.take(),
            scopes: vec![Vec::new()],
            next: 0,
            max: 0,
            span,
            loops: Vec::new(),
            defers: Vec::new(),
            defer_floor: 0,
            deferred: Vec::new(),
            pending_from: vec![(0, Vec::new())],
            deferred_code: Vec::new(),
        });

        // Arguments arrive in the first registers. Parameters can't be
        // assigned to, so they never need a cell.
        for p in params {
            let reg = self.alloc();
            self.declare(p.name.clone(), reg, false);
        }

        let ret = self.alloc();
        self.stmt(body, Some(ret));
        self.emit(Op::Return { src: ret }, span);
        // Before the cleanup blocks, whose code a task only runs once it
        // is already stopping.
        let deferred = merge_ranges(std::mem::take(&mut self.cur().deferred_code));
        let cleanups = self.cleanups();

        let mut f = self.fns.pop().unwrap();
        mark_tail_calls(&mut f.code);
        Proto {
            name,
            signature: signature(params, rtype),
            arity: params.len() as u8,
            num_regs: f.max,
            code: f.code,
            spans: f.spans,
            protos: f.protos,
            layouts: f.layouts.iter().map(Layout::pin).collect(),
            captures: f.captures,
            call_names: f.call_names,
            cleanups,
            deferred,
            native: 0,
        }
    }

    /// Compile a cleanup block for each set of deferred code that is
    /// pending somewhere in the function, and give the table of which
    /// instructions go to which.
    fn cleanups(&mut self) -> Vec<(u32, u32, u32)> {
        let ranges = self.cur().pending_from.clone();
        let mut blocks: HashMap<Vec<usize>, usize> = HashMap::new();
        for (_, ids) in &ranges {
            if ids.is_empty() || blocks.contains_key(ids) {
                continue;
            }
            let start = self.here() as usize;
            let deferred: Vec<Deferred> = ids
                .iter()
                .rev()
                .map(|&id| self.cur().deferred[id].clone())
                .collect();
            // Above every name the deferred code can see.
            let saved = self.mark();
            let top = deferred.iter().map(|d| d.mark).max().unwrap_or(0);
            self.release(top);
            for d in deferred {
                self.compile_deferred(&d);
            }
            let span = self.cur().span;
            self.emit(Op::Unwind, span);
            self.release(saved);
            blocks.insert(ids.clone(), start);
        }
        let end = self.cur().code.len();
        let mut table = Vec::new();
        for (i, (start, ids)) in ranges.iter().enumerate() {
            let stop = ranges.get(i + 1).map_or(end, |r| r.0);
            if let Some(&block) = blocks.get(ids) {
                if *start < stop {
                    table.push((*start as u32, stop as u32, block as u32));
                }
            }
        }
        table
    }

    fn cur(&mut self) -> &mut FnState {
        self.fns.last_mut().unwrap()
    }

    fn emit(&mut self, op: Op, span: Span) -> usize {
        let f = self.cur();
        f.code.push(op);
        f.spans.push(span);
        let at = f.code.len() - 1;
        // Note where the deferred code pending changes.
        let last = &f.pending_from.last().expect("there is a first range").1;
        if !(last.is_empty() && f.defers.is_empty()) {
            let ids: Vec<usize> = f.defers.iter().filter(|d| d.live).map(|d| d.id).collect();
            if ids != *last {
                f.pending_from.push((at, ids));
            }
        }
        at
    }

    /// Point the jump at `at` to the next instruction.
    fn patch(&mut self, at: usize) {
        let here = self.cur().code.len() as u32;
        match &mut self.cur().code[at] {
            Op::Jump { target }
            | Op::JumpIfFalse { target, .. }
            | Op::JumpIfTrue { target, .. } => *target = here,
            op => unreachable!("patching {op:?}, which is not a jump"),
        }
    }

    fn here(&mut self) -> u32 {
        self.cur().code.len() as u32
    }

    // ---- Registers and scopes -------------------------------------------------

    fn alloc(&mut self) -> Reg {
        let f = self.cur();
        let reg = f.next;
        match f.next.checked_add(1) {
            Some(next) => f.next = next,
            // Out of registers: the last one is used again, which makes
            // code that is wrong, and is reported instead of run.
            None => {
                let span = f.span;
                self.fail(
                    span,
                    format!(
                        "this function is too large: it needs more than {} values at once",
                        Reg::MAX
                    ),
                    "split it into smaller functions, or build a long list in parts",
                );
            }
        }
        let f = self.cur();
        f.max = f.max.max(f.next);
        reg
    }

    /// Note that the code at `span` can't be compiled, unless something
    /// before it couldn't be either.
    fn fail(&mut self, span: Span, message: String, help: &str) {
        self.compiler.error.get_or_insert_with(|| {
            Diagnostic::new(message)
                .with_span(span.start, span.end)
                .with_help(Some(help.into()))
        });
    }

    /// `n` consecutive registers; the first one.
    fn alloc_n(&mut self, n: usize) -> Reg {
        let start = self.mark();
        for _ in 0..n {
            self.alloc();
        }
        start
    }

    fn mark(&mut self) -> Reg {
        self.cur().next
    }

    /// Give back every register allocated since `mark`.
    fn release(&mut self, mark: Reg) {
        self.cur().next = mark;
    }

    fn declare(&mut self, name: Id, reg: Reg, cell: bool) {
        self.cur()
            .scopes
            .last_mut()
            .unwrap()
            .push(Local { name, reg, cell });
    }

    fn find_local(&self, f: usize, name: &Id) -> Option<&Local> {
        self.fns[f]
            .scopes
            .iter()
            .rev()
            .flat_map(|s| s.iter().rev())
            .find(|l| l.name == *name)
    }

    fn resolve(&mut self, name: &Id) -> Place {
        let f = self.fns.len() - 1;
        if !self.in_const {
            if let Some(l) = self.find_local(f, name) {
                return Place::Local {
                    reg: l.reg,
                    cell: l.cell,
                };
            }
            if let Some((index, cell)) = self.upvalue(f, name) {
                return Place::Upvalue { index, cell };
            }
        }
        if let Some(value) = self.compiler.consts.get(name) {
            return Place::Const(value.clone());
        }
        match self.compiler.globals.get(name) {
            Some(&slot) => Place::Global(slot),
            None => unreachable!("'{name}' is undefined; the type checker should have caught this"),
        }
    }

    /// The index of `name` among function `f`'s captured values, capturing
    /// it if needed, and whether it is a cell. `None` if no enclosing
    /// function declares it.
    fn upvalue(&mut self, f: usize, name: &Id) -> Option<(u16, bool)> {
        if f == 0 {
            return None;
        }
        // Inside `let g = fn() { ... }`, `g` is the closure itself, which
        // shadows any variable of that name outside it.
        let (capture, cell) = if self.fns[f].itself.as_ref() == Some(name) {
            (Capture::Itself, false)
        } else {
            match self.find_local(f - 1, name) {
                Some(l) => (Capture::Local(l.reg), l.cell),
                None => {
                    let (index, cell) = self.upvalue(f - 1, name)?;
                    (Capture::Upvalue(index), cell)
                }
            }
        };
        let captures = &mut self.fns[f].captures;
        let index = match captures.iter().position(|c| *c == capture) {
            Some(i) => i,
            None => {
                captures.push(capture);
                captures.len() - 1
            }
        };
        Some((index as u16, cell))
    }

    // ---- Statements ------------------------------------------------------------

    /// Compile `stmt`, putting its value in `dst` if there is one.
    fn stmt(&mut self, stmt: &Statement, dst: Option<Reg>) {
        match stmt {
            Statement::Block(stmts, tail) => {
                let mark = self.mark();
                self.cur().scopes.push(Vec::new());
                for s in stmts {
                    self.stmt(s, None);
                }
                match (tail, dst) {
                    (Some(tail), Some(dst)) => self.expr(tail, dst),
                    (Some(tail), None) => self.discard(tail),
                    (None, Some(dst)) => self.void(dst),
                    (None, None) => {}
                }
                // The block's value is in `dst` by now, below any register
                // the deferred code uses.
                let depth = self.cur().scopes.len();
                self.run_defers(depth);
                let f = self.cur();
                while f.defers.len() > f.defer_floor
                    && f.defers.last().is_some_and(|d| d.depth == depth)
                {
                    f.defers.pop();
                }
                self.cur().scopes.pop();
                self.release(mark);
            }
            Statement::Defer(body, _) => {
                let mark = self.mark();
                let f = self.cur();
                f.deferred.push(Deferred {
                    body: (**body).clone(),
                    scopes: f.scopes.clone(),
                    mark,
                });
                f.defers.push(Pending {
                    id: f.deferred.len() - 1,
                    depth: f.scopes.len(),
                    live: true,
                });
                if let Some(dst) = dst {
                    self.void(dst);
                }
            }
            Statement::Expr(e) => match dst {
                Some(dst) => self.expr(e, dst),
                None => self.discard(e),
            },
            Statement::Let { var, value, kind } => {
                // A constant inside a function is a `let` whose value the
                // checker has made sure is a constant expression.
                self.let_(var, value, *kind == LetKind::Var);
                if let Some(dst) = dst {
                    self.void(dst);
                }
            }
            Statement::If(cond, body) => {
                let mark = self.mark();
                let c = self.expr_any(cond);
                let skip = self.emit(Op::JumpIfFalse { cond: c, target: 0 }, cond.span);
                self.release(mark);
                self.stmt(body, None);
                self.patch(skip);
                if let Some(dst) = dst {
                    self.void(dst);
                }
            }
            Statement::While(cond, body) => {
                let start = self.here();
                let mark = self.mark();
                let c = self.expr_any(cond);
                let exit = self.emit(Op::JumpIfFalse { cond: c, target: 0 }, cond.span);
                self.release(mark);
                self.loop_body(Some(start), |fc| fc.stmt(body, None));
                self.emit(Op::Jump { target: start }, cond.span);
                self.patch(exit);
                self.end_loop();
                if let Some(dst) = dst {
                    self.void(dst);
                }
            }
            Statement::LetPattern { pattern, value, .. } => {
                self.let_pattern(pattern, value);
                if let Some(dst) = dst {
                    self.void(dst);
                }
            }
            Statement::For {
                pattern,
                iter,
                body,
            } => {
                let mark = self.mark();
                match range_bounds(iter, self.types) {
                    Some((start, end)) => self.for_range(pattern, start, end, body),
                    None if self.types.for_iter(iter).is_some_and(|f| f == "List::iter") => {
                        self.for_list(pattern, iter, body)
                    }
                    None => self.for_iter(pattern, iter, body),
                }
                self.release(mark);
                if let Some(dst) = dst {
                    self.void(dst);
                }
            }
            Statement::Break(span) | Statement::Continue(span) => {
                let depth = self.cur().loops.last().map_or(0, |l| l.depth);
                let ran = self.run_defers(depth + 1);
                let jump = self.emit(Op::Jump { target: 0 }, *span);
                self.still_pending(ran);
                let is_break = matches!(stmt, Statement::Break(_));
                let l = self
                    .cur()
                    .loops
                    .last_mut()
                    .expect("the checker rejects 'break' and 'continue' outside a loop");
                match (is_break, l.next) {
                    (true, _) => l.breaks.push(jump),
                    (false, None) => l.continues.push(jump),
                    (false, Some(next)) => {
                        self.cur().code[jump] = Op::Jump { target: next };
                    }
                }
                if let Some(dst) = dst {
                    self.void(dst);
                }
            }
            Statement::Return(value) => {
                let mark = self.mark();
                let src = match value {
                    Some(e) => self.expr_leaving(e),
                    None => {
                        let r = self.alloc();
                        self.void(r);
                        r
                    }
                };
                let span = value.as_ref().map_or(self.cur().span, |e| e.span);
                // So a call returned while code is deferred isn't a tail
                // call: the deferred code runs after it.
                let ran = self.run_defers(0);
                self.emit(Op::Return { src }, span);
                self.still_pending(ran);
                self.release(mark);
            }
        }
    }

    /// Compile the code deferred in blocks at `depth` (a `scopes.len()`)
    /// and deeper, last first, as when leaving them. Gives the defers it
    /// ran, which are no longer pending in the code that follows, up to
    /// the jump or return that leaves; [`FnCompiler::still_pending`] then
    /// puts them back for the code after it.
    fn run_defers(&mut self, depth: usize) -> Vec<usize> {
        let f = self.cur();
        let ran: Vec<usize> = (f.defer_floor..f.defers.len())
            .rev()
            .take_while(|&i| f.defers[i].depth >= depth)
            .collect();
        for &i in &ran {
            let f = self.cur();
            // Not pending from here on: it is running, then it has run.
            f.defers[i].live = false;
            let d = f.deferred[f.defers[i].id].clone();
            let start = self.here();
            self.compile_deferred(&d);
            let end = self.here();
            self.cur().deferred_code.push((start, end));
        }
        ran
    }

    /// Make the defers at `indices` pending again, after a way out that
    /// ran them.
    fn still_pending(&mut self, indices: Vec<usize>) {
        let f = self.cur();
        for i in indices {
            f.defers[i].live = true;
        }
    }

    /// Compile deferred code in the scopes it was deferred in, into
    /// registers above everything in use, so it changes nothing but what it
    /// assigns to. While it is compiled, the defers around it are hidden,
    /// so leaving a block inside it runs only its own.
    fn compile_deferred(&mut self, d: &Deferred) {
        let f = self.cur();
        let here = std::mem::replace(&mut f.scopes, d.scopes.clone());
        let floor = std::mem::replace(&mut f.defer_floor, f.defers.len());
        let mark = self.mark();
        self.stmt(&d.body, None);
        self.release(mark);
        let f = self.cur();
        f.scopes = here;
        f.defer_floor = floor;
    }

    /// Compile a loop's body with `continue` going to `next` (or, if it
    /// isn't known yet, to wherever [`FnCompiler::continue_here`] is
    /// called). [`FnCompiler::end_loop`] finishes the loop.
    fn loop_body(&mut self, next: Option<u32>, body: impl FnOnce(&mut Self)) {
        let depth = self.cur().scopes.len();
        self.cur().loops.push(Loop {
            depth,
            next,
            continues: Vec::new(),
            breaks: Vec::new(),
        });
        body(self);
    }

    /// Point the innermost loop's `continue`s at the next instruction.
    fn continue_here(&mut self) {
        let continues = std::mem::take(&mut self.cur().loops.last_mut().unwrap().continues);
        for at in continues {
            self.patch(at);
        }
    }

    /// Finish the innermost loop: its `break`s go to the next instruction.
    fn end_loop(&mut self) {
        let l = self.cur().loops.pop().expect("a loop is being compiled");
        debug_assert!(l.continues.is_empty(), "every continue is patched");
        for at in l.breaks {
            self.patch(at);
        }
    }

    /// `for var in start..end { body }`, as a loop that counts, without
    /// making an `Iter`. `end` is evaluated once, before the first
    /// iteration, as `Iter::range` would.
    fn for_range(&mut self, pattern: &Pattern, start: &Expr, end: &Expr, body: &Statement) {
        let i = self.alloc();
        self.expr(start, i);
        let limit = self.alloc();
        self.expr(end, limit);
        let one = self.alloc();
        let top = self.here();
        let more = self.alloc();
        self.emit(
            Op::LtI {
                dst: more,
                a: i,
                b: limit,
            },
            end.span,
        );
        let exit = self.emit(
            Op::JumpIfFalse {
                cond: more,
                target: 0,
            },
            end.span,
        );
        // The loop variable is the count itself: it is immutable, so
        // nothing in the body can change it, and a closure copies it.
        self.cur().scopes.push(Vec::new());
        self.bind_loop_pattern(pattern, i);
        self.loop_body(None, |fc| fc.stmt(body, None));
        self.cur().scopes.pop();
        self.continue_here();
        // `i < limit`, so this can't overflow.
        self.emit(Op::LoadInt { dst: one, value: 1 }, pattern.span);
        self.emit(
            Op::AddI {
                dst: i,
                a: i,
                b: one,
            },
            pattern.span,
        );
        self.emit(Op::Jump { target: top }, pattern.span);
        self.patch(exit);
        self.end_loop();
    }

    /// `for pattern in list { body }`, as a loop over the list's indexes,
    /// without making an `Iter`. A list never changes, so its length is
    /// read once, and this goes over the same values `List::iter` would.
    fn for_list(&mut self, pattern: &Pattern, list: &Expr, body: &Statement) {
        let l = self.alloc();
        self.expr(list, l);
        let len = self.alloc();
        let index = self.compiler.globals[&Id::from("List::len")];
        let arg = self.alloc();
        self.emit(Op::GetGlobal { dst: len, index }, list.span);
        self.emit(Op::Move { dst: arg, src: l }, list.span);
        self.emit(
            Op::Call {
                dst: len,
                callee: len,
                argc: 1,
            },
            list.span,
        );
        self.release(arg);
        let i = self.alloc();
        self.emit(Op::LoadInt { dst: i, value: 0 }, list.span);
        let one = self.alloc();
        let more = self.alloc();
        let x = self.alloc();
        let top = self.here();
        self.emit(
            Op::LtI {
                dst: more,
                a: i,
                b: len,
            },
            list.span,
        );
        let exit = self.emit(
            Op::JumpIfFalse {
                cond: more,
                target: 0,
            },
            list.span,
        );
        self.emit(
            Op::Index {
                dst: x,
                list: l,
                index: i,
            },
            pattern.span,
        );
        self.cur().scopes.push(Vec::new());
        self.bind_loop_pattern(pattern, x);
        self.loop_body(None, |fc| fc.stmt(body, None));
        self.cur().scopes.pop();
        self.continue_here();
        self.emit(Op::LoadInt { dst: one, value: 1 }, pattern.span);
        self.emit(
            Op::AddI {
                dst: i,
                a: i,
                b: one,
            },
            pattern.span,
        );
        self.emit(Op::Jump { target: top }, pattern.span);
        self.patch(exit);
        self.end_loop();
    }

    /// A piece of a template string, as a string, into `dst`: its text, or
    /// its expression's value, passed to the `to_str` method the checker
    /// found for it unless it is a string already.
    fn template_part(&mut self, part: &TemplatePart, dst: Reg, span: Span) {
        match part {
            TemplatePart::Text(text) => {
                let index = self.compiler.literal(text);
                self.emit(Op::LoadStr { dst, index }, span);
            }
            TemplatePart::Expr(e) => match self.types.template_to_str(e).cloned() {
                None => self.expr(e, dst),
                Some(global) => {
                    let callee = self.alloc();
                    let index = self.compiler.globals[&global];
                    self.emit(Op::GetGlobal { dst: callee, index }, e.span);
                    let arg = self.alloc();
                    self.expr(e, arg);
                    let at = self.emit(
                        Op::Call {
                            dst,
                            callee,
                            argc: 1,
                        },
                        e.span,
                    );
                    self.cur().call_names.insert(at, global);
                    self.release(callee);
                }
            },
        }
    }

    /// `for pattern in iter { body }`: call the `Iter`'s step function until
    /// it gives `None`.
    fn for_iter(&mut self, pattern: &Pattern, iter: &Expr, body: &Statement) {
        let it = self.alloc();
        self.expr(iter, it);
        if let Some(global) = self.types.for_iter(iter).cloned() {
            // Get the `Iter` from the value's `iter` method.
            let callee = self.alloc();
            let index = self.compiler.globals[&global];
            self.emit(Op::GetGlobal { dst: callee, index }, iter.span);
            let arg = self.alloc();
            self.emit(Op::Move { dst: arg, src: it }, iter.span);
            let at = self.emit(
                Op::Call {
                    dst: it,
                    callee,
                    argc: 1,
                },
                iter.span,
            );
            self.cur().call_names.insert(at, global);
            self.release(callee);
        }
        let (step_field, some_tag) = self.iter_layout();
        let step = self.alloc();
        self.emit(
            Op::GetField {
                dst: step,
                obj: it,
                index: step_field,
            },
            iter.span,
        );
        let item = self.alloc();
        let more = self.alloc();
        let callee = self.alloc();
        let top = self.here();
        self.emit(
            Op::Move {
                dst: callee,
                src: step,
            },
            iter.span,
        );
        self.emit(
            Op::Call {
                dst: item,
                callee,
                argc: 0,
            },
            iter.span,
        );
        self.emit(
            Op::TestTag {
                dst: more,
                obj: item,
                tag: some_tag,
            },
            iter.span,
        );
        let exit = self.emit(
            Op::JumpIfFalse {
                cond: more,
                target: 0,
            },
            iter.span,
        );
        let x = self.alloc();
        self.emit(
            Op::GetField {
                dst: x,
                obj: item,
                index: 0,
            },
            pattern.span,
        );
        self.cur().scopes.push(Vec::new());
        self.bind_loop_pattern(pattern, x);
        self.loop_body(Some(top), |fc| fc.stmt(body, None));
        self.cur().scopes.pop();
        self.emit(Op::Jump { target: top }, iter.span);
        self.patch(exit);
        self.end_loop();
    }

    /// The index of `Iter`'s field `step`, and the tag of `Option::Some`.
    fn iter_layout(&self) -> (u16, u32) {
        let step = match &self.compiler.data["Iter"] {
            DataDef::Struct { fields, .. } => fields.iter().position(|f| f == "step"),
            DataDef::Enum { .. } => None,
        };
        let some = match &self.compiler.data["Option"] {
            DataDef::Enum { variants } => variants.iter().position(|(v, _)| v == "Some"),
            DataDef::Struct { .. } => None,
        };
        (
            step.expect("the prelude's Iter has a field 'step'") as u16,
            some.expect("the prelude's Option has a variant 'Some'") as u32,
        )
    }

    /// Bind a `for` loop's pattern to the value in `reg`, each time
    /// around. A name is the register itself.
    fn bind_loop_pattern(&mut self, pattern: &Pattern, reg: Reg) {
        match &pattern.kind {
            PatternKind::Binding(var) => self.declare(var.name.clone(), reg, false),
            _ => self.irrefutable_pattern(pattern, reg),
        }
    }

    /// Bind the names in `pattern`, which the checker has made sure
    /// matches every value, to the parts of the value in `value`.
    fn irrefutable_pattern(&mut self, pattern: &Pattern, value: Reg) {
        let mut fails = Vec::new();
        self.pattern(pattern, value, &mut fails);
        // An or-pattern such as `true | false` still tests its
        // alternatives, though one of them always matches.
        if !fails.is_empty() {
            let matched = self.emit(Op::Jump { target: 0 }, pattern.span);
            for f in fails {
                self.patch(f);
            }
            self.emit(Op::NoMatch, pattern.span);
            self.patch(matched);
        }
    }

    /// `let pattern = value;`
    fn let_pattern(&mut self, pattern: &Pattern, value: &Expr) {
        let reg = self.alloc();
        self.expr(value, reg);
        self.irrefutable_pattern(pattern, reg);

        // A REPL input's top-level names outlive the input, so they are
        // globals too.
        if self.repl && self.fns.len() == 1 && self.cur().scopes.len() == 1 {
            let mut names = Vec::new();
            pattern_bindings(pattern, &mut names);
            for (name, _) in names {
                let src = self
                    .find_local(0, &name)
                    .expect("the pattern has just bound it")
                    .reg;
                let index = self.compiler.define_global(name);
                self.emit(Op::SetGlobal { index, src }, pattern.span);
            }
        }
    }

    fn let_(&mut self, var: &Variable, value: &Expr, mutable: bool) {
        let reg = self.alloc();

        // A REPL input's top-level `let` outlives the input, so it is a global.
        if self.repl && self.fns.len() == 1 && self.cur().scopes.len() == 1 {
            // A closure can call itself through the new global, so it is
            // defined first; any other value sees the old one, if any.
            let slot = if value.is_closure() {
                let slot = self.compiler.define_global(var.name.clone());
                self.expr(value, reg);
                slot
            } else {
                self.expr(value, reg);
                self.compiler.define_global(var.name.clone())
            };
            self.emit(
                Op::SetGlobal {
                    index: slot,
                    src: reg,
                },
                var.span,
            );
            self.release(reg);
            return;
        }

        // Only a `var` can change, so only a captured `var` needs a cell.
        let cell = mutable && self.captured.contains(&decl_key(var));
        if !mutable && value.is_closure() {
            // Inside the closure, its name refers to the closure itself
            // (see `upvalue`).
            self.let_name = Some(var.name.clone());
            self.expr(value, reg);
            self.declare(var.name.clone(), reg, false);
            return;
        }
        if cell && value.is_closure() {
            // The closure captures its own `var`: make the cell first so the
            // closure can capture it, then fill it with the closure.
            self.emit(Op::LoadVoid { dst: reg }, var.span);
            self.emit(Op::NewCell { dst: reg, src: reg }, var.span);
            self.declare(var.name.clone(), reg, true);
            let closure = self.alloc();
            self.expr(value, closure);
            self.emit(
                Op::SetCell {
                    cell: reg,
                    src: closure,
                },
                var.span,
            );
            self.release(closure);
            return;
        }

        // Any other value is compiled before the name is declared, so it
        // sees an earlier variable of the same name (`let a = a + 1;`).
        self.expr(value, reg);
        if cell {
            self.emit(Op::NewCell { dst: reg, src: reg }, var.span);
        }
        self.declare(var.name.clone(), reg, cell);
    }

    fn void(&mut self, dst: Reg) {
        let span = self.cur().span;
        self.emit(Op::LoadVoid { dst }, span);
    }

    // ---- Expressions -------------------------------------------------------------

    /// Evaluate `e` for its side effects only.
    fn discard(&mut self, e: &Expr) {
        let r = self.alloc();
        self.expr(e, r);
        self.release(r);
    }

    /// Evaluate `e` into some register and return it: the variable's own
    /// register when `e` is a local variable not in a cell, else a new
    /// temporary. The caller releases it.
    fn expr_any(&mut self, e: &Expr) -> Reg {
        match &e.kind {
            Expression::Grouping(inner) => return self.expr_any(inner),
            Expression::Var(name) if !self.in_const => {
                let f = self.fns.len() - 1;
                if let Some(Local {
                    reg, cell: false, ..
                }) = self.find_local(f, name)
                {
                    return *reg;
                }
            }
            _ => {}
        }
        let r = self.alloc();
        self.expr(e, r);
        r
    }

    /// Evaluate `e`, which the function may return after running its
    /// deferred code, into some register and return it. While code is
    /// deferred that is never a variable's own register: the deferred code
    /// may assign to the variable, and the value returned is the one it had
    /// at the `return`.
    fn expr_leaving(&mut self, e: &Expr) -> Reg {
        let f = self.cur();
        if f.defers.len() > f.defer_floor {
            let r = self.alloc();
            self.expr(e, r);
            r
        } else {
            self.expr_any(e)
        }
    }

    /// Load the integer literal at `span`, whose value is `value`, as a
    /// value of the type the checker gave it.
    fn load_int(&mut self, dst: Reg, value: i128, span: Span) {
        // The checker has made sure the type has the value.
        let op = match self.types.int(span) {
            IntKind::U64 => Op::LoadUInt {
                dst,
                value: value as u64,
            },
            _ => Op::LoadInt {
                dst,
                value: value as i64,
            },
        };
        self.emit(op, span);
    }

    /// Evaluate `e` into `dst`. Temporaries it needs are released afterwards.
    fn expr(&mut self, e: &Expr, dst: Reg) {
        let mark = self.mark();
        let span = e.span;
        match &e.kind {
            Expression::Int(value) => self.load_int(dst, *value, span),
            Expression::Float(value) if self.types.is_f32(span) => {
                let value = *value as f32;
                self.emit(Op::LoadF32 { dst, value }, span);
            }
            Expression::Float(value) => {
                self.emit(Op::LoadFloat { dst, value: *value }, span);
            }
            Expression::True | Expression::False => {
                let value = matches!(e.kind, Expression::True);
                self.emit(Op::LoadBool { dst, value }, span);
            }
            Expression::Void => {
                self.emit(Op::LoadVoid { dst }, span);
            }
            Expression::String(s) => {
                let index = self.compiler.literal(s);
                self.emit(Op::LoadStr { dst, index }, span);
            }
            Expression::Template(parts) => {
                // Build the string up in a register of its own: `dst` may be
                // a variable that a later part reads.
                let mark = self.mark();
                let acc = self.alloc();
                for (i, part) in parts.iter().enumerate() {
                    if i == 0 {
                        self.template_part(part, acc, span);
                    } else {
                        let r = self.alloc();
                        self.template_part(part, r, span);
                        self.emit(
                            Op::AddS {
                                dst: acc,
                                a: acc,
                                b: r,
                            },
                            span,
                        );
                        self.release(r);
                    }
                }
                self.emit(Op::Move { dst, src: acc }, span);
                self.release(mark);
            }
            Expression::Grouping(inner) => self.expr(inner, dst),
            Expression::Unary(op, operand) => {
                let src = self.expr_any(operand);
                let mut after = None;
                let op = match op {
                    Op1::Not => Op::Not { dst, src },
                    Op1::BitNot => match self.types.operand(e) {
                        OperandType::Int(IntKind::U64) => Op::UInt {
                            op: UOp::Not,
                            dst,
                            a: src,
                            b: src,
                        },
                        // Flipping the bits of an unsigned number makes
                        // the ones above its type's width 1s.
                        OperandType::Int(kind) => {
                            if !kind.signed() {
                                after = Some(wrap(dst, kind));
                            }
                            Op::BitNotI { dst, src }
                        }
                        _ => Op::BitNotI { dst, src },
                    },
                    Op1::Negate => match self.types.operand(e) {
                        OperandType::Float => Op::NegF { dst, src },
                        OperandType::F32 => Op::NegF32 { dst, src },
                        OperandType::Int(kind) => {
                            after = fit(dst, kind, rt::ERR_NEG);
                            Op::NegI { dst, src }
                        }
                        _ => Op::NegI { dst, src },
                    },
                };
                self.emit(op, span);
                if let Some(after) = after {
                    self.emit(after, span);
                }
            }
            Expression::BinOp(l, op @ (Op2::And | Op2::Or), r) => {
                // Short-circuit: only evaluate `r` if `l` doesn't decide.
                self.expr(l, dst);
                let jump = match op {
                    Op2::And => Op::JumpIfFalse {
                        cond: dst,
                        target: 0,
                    },
                    _ => Op::JumpIfTrue {
                        cond: dst,
                        target: 0,
                    },
                };
                let done = self.emit(jump, span);
                self.expr(r, dst);
                self.patch(done);
            }
            Expression::BinOp(l, op, r) => self.binop(e, l, op, r, dst),
            Expression::If(cond, then, otherwise) => {
                let c = self.expr_any(cond);
                let to_else = self.emit(Op::JumpIfFalse { cond: c, target: 0 }, cond.span);
                self.release(mark);
                self.stmt(then, Some(dst));
                let to_end = self.emit(Op::Jump { target: 0 }, span);
                self.patch(to_else);
                self.stmt(otherwise, Some(dst));
                self.patch(to_end);
            }
            Expression::Var(name) => {
                let op = match self.resolve(name) {
                    Place::Const(value) => {
                        let outer = std::mem::replace(&mut self.in_const, true);
                        self.expr(&value, dst);
                        self.in_const = outer;
                        // Nothing more to emit.
                        Op::Move { dst, src: dst }
                    }
                    Place::Local { reg, cell: false } => Op::Move { dst, src: reg },
                    Place::Local { reg, cell: true } => Op::GetCell { dst, cell: reg },
                    Place::Upvalue { index, cell: false } => Op::GetUpvalue { dst, index },
                    Place::Upvalue { index, cell: true } => Op::GetUpvalueCell { dst, index },
                    Place::Global(index) => Op::GetGlobal { dst, index },
                };
                if op != (Op::Move { dst, src: dst }) {
                    self.emit(op, span);
                }
            }
            Expression::Assign(name, value) => {
                let src = self.expr_any(value);
                let op = match self.resolve(name) {
                    Place::Local { reg, cell: false } => Op::Move { dst: reg, src },
                    Place::Local { reg, cell: true } => Op::SetCell { cell: reg, src },
                    Place::Upvalue { index, cell: true } => Op::SetUpvalueCell { index, src },
                    Place::Upvalue { cell: false, .. } => {
                        unreachable!("'{name}' is assigned but immutable; the type checker should have caught this")
                    }
                    Place::Global(index) => Op::SetGlobal { index, src },
                    Place::Const(_) => {
                        unreachable!(
                            "'{name}' is a constant; the type checker should have caught this"
                        )
                    }
                };
                self.emit(op, span);
                // An assignment's value is the value assigned.
                if src != dst {
                    self.emit(Op::Move { dst, src }, span);
                }
            }
            Expression::Call(callee, args)
                if matches!(callee.kind, Expression::Path(..))
                    && self.types.function(callee).is_none() =>
            {
                let Expression::Path(enum_name, variant) = &callee.kind else {
                    unreachable!()
                };
                let layout = self.variant_layout(enum_name, variant);
                let start = self.alloc_n(args.len());
                for (i, arg) in args.iter().enumerate() {
                    self.expr(arg, start + i as Reg);
                }
                self.new_data(dst, layout, start, args.len(), span);
            }
            Expression::Path(..) if self.types.function(e).is_some() => {
                let index = self.compiler.globals[self.types.function(e).unwrap()];
                self.emit(Op::GetGlobal { dst, index }, span);
            }
            Expression::Path(enum_name, variant) => {
                let layout = self.variant_layout(enum_name, variant);
                self.new_data(dst, layout, 0, 0, span);
            }
            Expression::StructLit {
                name, fields, base, ..
            } => self.struct_lit(name, fields, base.as_deref(), dst, span),
            Expression::Field(obj, _, _) => {
                let obj = self.expr_any(obj);
                let index = self.types.field(e);
                let owner = self.types.field_struct(e).cloned();
                self.get_field(dst, obj, owner.as_ref(), index, span);
            }
            Expression::Match(scrutinee, arms) => self.match_(scrutinee, arms, dst, span),
            Expression::Error(_) => {
                unreachable!("the checker reports errors before anything is compiled")
            }
            Expression::Try(inner) => {
                // `Ok(v)` or `Some(v)` gives `v`. Anything else (`Err(e)` or
                // `None`) is returned as it is: a value's representation
                // doesn't depend on its type arguments, so it is also the
                // function's `Err(e)` or `None`.
                let mark = self.mark();
                let value = self.expr_leaving(inner);
                let (enum_name, variant) = match self.types.try_on(e) {
                    TryOn::Option => ("Option", "Some"),
                    TryOn::Result => ("Result", "Ok"),
                };
                let tag = self.variant_tag(&enum_name.into(), &variant.into());
                let ok = self.alloc();
                self.emit(
                    Op::TestTag {
                        dst: ok,
                        obj: value,
                        tag,
                    },
                    span,
                );
                let jump = self.emit(
                    Op::JumpIfTrue {
                        cond: ok,
                        target: 0,
                    },
                    span,
                );
                let ran = self.run_defers(0);
                self.emit(Op::Return { src: value }, span);
                self.still_pending(ran);
                self.patch(jump);
                self.emit(
                    Op::GetField {
                        dst,
                        obj: value,
                        index: 0,
                    },
                    span,
                );
                self.release(mark);
            }
            Expression::Call(callee, args) => {
                let base = self.alloc();
                let method = self.types.function(callee).cloned();
                let mut argc = args.len() as u8;
                match (&callee.kind, &method) {
                    // `obj.name(args)` calls `Type::name(obj, args)`.
                    (Expression::Field(obj, ..), Some(global)) => {
                        let index = self.compiler.globals[global];
                        self.emit(Op::GetGlobal { dst: base, index }, callee.span);
                        let r = self.alloc();
                        self.expr(obj, r);
                        // The value the method is called on is an argument
                        // too, and the parser allows 255 without it.
                        argc = argc.checked_add(1).unwrap_or_else(|| {
                            self.fail(
                                span,
                                "a method call cannot have more than 254 arguments".to_string(),
                                "pass some of them together, in a struct or a list",
                            );
                            argc
                        });
                    }
                    _ => self.expr(callee, base),
                }
                for arg in args {
                    let r = self.alloc();
                    self.expr(arg, r);
                }
                let at = self.emit(
                    Op::Call {
                        dst,
                        callee: base,
                        argc,
                    },
                    span,
                );
                match (&callee.kind, method) {
                    (_, Some(global)) => {
                        self.cur().call_names.insert(at, global);
                    }
                    (Expression::Var(name), None) => {
                        self.cur().call_names.insert(at, name.clone());
                    }
                    _ => {}
                }
            }
            Expression::List(items) => {
                let start = self.mark();
                for x in items {
                    let r = self.alloc();
                    self.expr(x, r);
                }
                let count =
                    u32::try_from(items.len()).expect("a list literal this long fits in memory");
                self.emit(Op::NewList { dst, start, count }, span);
            }
            Expression::Tuple(items) => {
                let start = self.alloc_n(items.len());
                for (i, x) in items.iter().enumerate() {
                    self.expr(x, start + i as Reg);
                }
                let layout = self.compiler.tuple_layout(items.len());
                self.new_data(dst, layout, start, items.len(), span);
            }
            Expression::Index(list, index) => {
                // Use the list variable's own register only if the index
                // can't assign to it first.
                let l = if is_simple(index) {
                    self.expr_any(list)
                } else {
                    let r = self.alloc();
                    self.expr(list, r);
                    r
                };
                let i = self.expr_any(index);
                self.emit(
                    Op::Index {
                        dst,
                        list: l,
                        index: i,
                    },
                    span,
                );
            }
            Expression::Closure(params, rtype, body) => {
                let proto = self.function(None, params, rtype.as_ref(), body, span);
                let protos = &mut self.cur().protos;
                protos.push(Arc::new(proto));
                let index = (protos.len() - 1) as u32;
                self.emit(Op::Closure { dst, proto: index }, span);
            }
        }
        self.release(mark);
    }

    fn binop(&mut self, e: &Expr, l: &Expr, op: &Op2, r: &Expr, dst: Reg) {
        // Use a local's register for the left operand directly only if the
        // right operand can't assign to it before the operation reads it.
        let a = if is_simple(r) {
            self.expr_any(l)
        } else {
            let t = self.alloc();
            self.expr(l, t);
            t
        };
        let b = self.expr_any(r);

        use OperandType::{Bool, Float, Str};
        let negate = matches!(op, Op2::NotEqual);
        let t = self.types.operand(e);
        let float = t == Float;
        // A `u64` has instructions of its own; every other integer type
        // uses an int's, followed by a check that the result is one of
        // the type's values if it might not be.
        let kind = match t {
            OperandType::Int(kind) => Some(kind),
            _ => None,
        };
        let int = kind.is_some();
        let mut after = None;
        let op = if t == OperandType::F32 {
            let f = |op, a, b| Op::F32 { op, dst, a, b };
            match op {
                Op2::Addition => f(FOp::Add, a, b),
                Op2::Subtraction => f(FOp::Sub, a, b),
                Op2::Multiplication => f(FOp::Mul, a, b),
                Op2::Division => f(FOp::Div, a, b),
                Op2::Modulo => f(FOp::Rem, a, b),
                Op2::LessThan => f(FOp::Lt, a, b),
                Op2::LessEqual => f(FOp::Le, a, b),
                Op2::GreaterThan => f(FOp::Lt, b, a),
                Op2::GreaterEqual => f(FOp::Le, b, a),
                Op2::Equal | Op2::NotEqual => f(FOp::Eq, a, b),
                _ => unreachable!("the checker allows only arithmetic and comparison on f32s"),
            }
        } else if kind == Some(IntKind::U64) {
            let u = |op, a, b| Op::UInt { op, dst, a, b };
            match op {
                Op2::Addition => u(UOp::Add, a, b),
                Op2::Subtraction => u(UOp::Sub, a, b),
                Op2::Multiplication => u(UOp::Mul, a, b),
                Op2::Division => u(UOp::Div, a, b),
                Op2::Modulo => u(UOp::Rem, a, b),
                Op2::LessThan => u(UOp::Lt, a, b),
                Op2::LessEqual => u(UOp::Le, a, b),
                Op2::GreaterThan => u(UOp::Lt, b, a),
                Op2::GreaterEqual => u(UOp::Le, b, a),
                Op2::Equal | Op2::NotEqual => u(UOp::Eq, a, b),
                Op2::BitAnd => u(UOp::And, a, b),
                Op2::BitOr => u(UOp::Or, a, b),
                Op2::BitXor => u(UOp::Xor, a, b),
                Op2::ShiftLeft => u(UOp::Shl, a, b),
                Op2::ShiftRight => u(UOp::Shr, a, b),
                Op2::And | Op2::Or => unreachable!("logical operators are compiled separately"),
            }
        } else {
            let bits = kind.map_or(64, IntKind::bits);
            let fits = |error| kind.and_then(|kind| fit(dst, kind, error));
            match op {
                Op2::Addition if float => Op::AddF { dst, a, b },
                Op2::Addition if t == Str => Op::AddS { dst, a, b },
                Op2::Addition => {
                    after = fits(rt::ERR_ADD);
                    Op::AddI { dst, a, b }
                }
                Op2::Subtraction if float => Op::SubF { dst, a, b },
                Op2::Subtraction => {
                    after = fits(rt::ERR_SUB);
                    Op::SubI { dst, a, b }
                }
                Op2::Multiplication if float => Op::MulF { dst, a, b },
                Op2::Multiplication => {
                    after = fits(rt::ERR_MUL);
                    Op::MulI { dst, a, b }
                }
                Op2::Division if float => Op::DivF { dst, a, b },
                Op2::Division => {
                    // Only a signed type's least value, divided by -1,
                    // gives a quotient the type doesn't have.
                    after = fits(rt::ERR_DIV).filter(|_| kind.is_some_and(IntKind::signed));
                    Op::DivI { dst, a, b }
                }
                Op2::Modulo if float => Op::RemF { dst, a, b },
                Op2::Modulo => Op::RemI { dst, a, b },
                Op2::LessThan if float => Op::LtF { dst, a, b },
                Op2::LessThan if int => Op::LtI { dst, a, b },
                Op2::LessThan => Op::LtD { dst, a, b },
                Op2::LessEqual if float => Op::LeF { dst, a, b },
                Op2::LessEqual if int => Op::LeI { dst, a, b },
                Op2::LessEqual => Op::LeD { dst, a, b },
                Op2::GreaterThan if float => Op::LtF { dst, a: b, b: a },
                Op2::GreaterThan if int => Op::LtI { dst, a: b, b: a },
                Op2::GreaterThan => Op::LtD { dst, a: b, b: a },
                Op2::GreaterEqual if float => Op::LeF { dst, a: b, b: a },
                Op2::GreaterEqual if int => Op::LeI { dst, a: b, b: a },
                Op2::GreaterEqual => Op::LeD { dst, a: b, b: a },
                Op2::Equal | Op2::NotEqual => match t {
                    Float => Op::EqF { dst, a, b },
                    Bool => Op::EqB { dst, a, b },
                    Str => Op::EqS { dst, a, b },
                    OperandType::Data => Op::EqD { dst, a, b },
                    _ => Op::EqI { dst, a, b },
                },
                Op2::BitAnd => Op::AndI { dst, a, b },
                Op2::BitOr => Op::OrI { dst, a, b },
                Op2::BitXor => Op::XorI { dst, a, b },
                Op2::ShiftLeft => {
                    // The bits moved past the top of a narrow type are
                    // lost, as an int's are.
                    after = kind
                        .filter(|kind| kind.bits() < 64)
                        .map(|kind| wrap(dst, kind));
                    Op::ShlI { dst, a, b, bits }
                }
                Op2::ShiftRight => Op::ShrI { dst, a, b, bits },
                Op2::And | Op2::Or => unreachable!("logical operators are compiled separately"),
            }
        };
        self.emit(op, e.span);
        if let Some(after) = after {
            self.emit(after, e.span);
        }
        if negate {
            self.emit(Op::Not { dst, src: dst }, e.span);
        }
    }
}

impl FnCompiler<'_> {
    // ---- Structs and enums -----------------------------------------------------

    fn variant_layout(&self, enum_name: &Id, variant: &Id) -> Arc<Layout> {
        match &self.compiler.data[enum_name] {
            DataDef::Enum { variants } => {
                let (_, layout) = variants
                    .iter()
                    .find(|(v, _)| v == variant)
                    .expect("the type checker checks variants");
                layout.clone()
            }
            DataDef::Struct { .. } => unreachable!("'{enum_name}' is a struct"),
        }
    }

    /// The tag of a variant, which is its index.
    fn variant_tag(&self, enum_name: &Id, variant: &Id) -> u32 {
        self.variant_layout(enum_name, variant).tag
    }

    fn struct_def(&self, name: &Id) -> (Arc<Layout>, Vec<Id>) {
        match &self.compiler.data[name] {
            DataDef::Struct { layout, fields, .. } => (layout.clone(), fields.clone()),
            DataDef::Enum { .. } => unreachable!("'{name}' is an enum"),
        }
    }

    /// Make a value with `layout` from the `count` registers from `start`.
    fn new_data(&mut self, dst: Reg, layout: Arc<Layout>, start: Reg, count: usize, span: Span) {
        let index = self.layout_index(layout);
        let op = Op::NewData {
            dst,
            layout: index,
            start,
            count: count as u16,
        };
        self.emit(op, span);
    }

    /// The number of `layout` among the current function's.
    fn layout_index(&mut self, layout: Arc<Layout>) -> u32 {
        let layouts = &mut self.cur().layouts;
        let index = match layouts.iter().position(|l| Arc::ptr_eq(l, &layout)) {
            Some(i) => i,
            None => {
                layouts.push(layout);
                layouts.len() - 1
            }
        };
        index as u32
    }

    /// Read field `index` of the value in `obj`, a value of the struct
    /// `owner` if that is known. A packed struct's field is read from where
    /// the compiler put it.
    fn get_field(&mut self, dst: Reg, obj: Reg, owner: Option<&Id>, index: u16, span: Span) {
        let packing = match owner.and_then(|n| self.compiler.data.get(n)) {
            Some(DataDef::Struct { layout, .. }) => layout.packing.clone(),
            _ => None,
        };
        let op = match packing.map(|p| p.fields[index as usize].clone()) {
            Some(field) => {
                let offset = field.offset as u8;
                match field.kind {
                    FieldKind::Leaf(leaf) => Op::GetLeaf {
                        dst,
                        obj,
                        offset,
                        leaf,
                    },
                    FieldKind::Struct(inner) => Op::GetInner {
                        dst,
                        obj,
                        offset,
                        layout: self.layout_index(inner),
                    },
                }
            }
            None => Op::GetField { dst, obj, index },
        };
        self.emit(op, span);
    }

    fn struct_lit(
        &mut self,
        name: &Id,
        fields: &[FieldInit],
        base: Option<&Expr>,
        dst: Reg,
        span: Span,
    ) {
        let (layout, names) = self.struct_def(name);
        let start = self.alloc_n(names.len());
        // Fields are evaluated in the order written, each into its slot.
        let mut given = vec![false; names.len()];
        for f in fields {
            let i = names
                .iter()
                .position(|n| *n == f.name)
                .expect("the type checker checks fields");
            given[i] = true;
            self.expr(&f.value, start + i as Reg);
        }
        if let Some(base) = base {
            let obj = self.expr_any(base);
            for (i, _) in given.iter().enumerate().filter(|(_, g)| !**g) {
                self.get_field(start + i as Reg, obj, Some(name), i as u16, base.span);
            }
        }
        self.new_data(dst, layout, start, names.len(), span);
    }

    fn match_(&mut self, scrutinee: &Expr, arms: &[Arm], dst: Reg, span: Span) {
        // Copy the value, so a guard that assigns to the variable matched on
        // can't change what later arms see.
        let value = self.alloc();
        self.expr(scrutinee, value);
        let mut ends = Vec::new();
        for arm in arms {
            let mark = self.mark();
            self.cur().scopes.push(Vec::new());
            let mut fails = Vec::new();
            self.pattern(&arm.pattern, value, &mut fails);
            if let Some(guard) = &arm.guard {
                let m = self.mark();
                let cond = self.expr_any(guard);
                fails.push(self.emit(Op::JumpIfFalse { cond, target: 0 }, guard.span));
                self.release(m);
            }
            self.stmt(&arm.body, Some(dst));
            ends.push(self.emit(Op::Jump { target: 0 }, span));
            for f in fails {
                self.patch(f);
            }
            self.cur().scopes.pop();
            self.release(mark);
        }
        self.emit(Op::NoMatch, span);
        for e in ends {
            self.patch(e);
        }
    }

    /// Test that the value in `value` matches `p`, adding a jump to `fails`
    /// for each check that fails, and bind the names in `p`.
    fn pattern(&mut self, p: &Pattern, value: Reg, fails: &mut Vec<usize>) {
        match &p.kind {
            // `void` is its type's only value, so it always matches.
            PatternKind::Wildcard | PatternKind::Void => {}
            PatternKind::Or(alternatives) => self.or_pattern(alternatives, value, fails),
            PatternKind::Error(_) => {
                unreachable!("the checker reports errors before anything is compiled")
            }
            PatternKind::Binding(var) => {
                let reg = self.alloc();
                self.emit(
                    Op::Move {
                        dst: reg,
                        src: value,
                    },
                    p.span,
                );
                self.bind(var, reg);
            }
            PatternKind::Int(i) => {
                let t = self.alloc();
                self.load_int(t, *i, p.span);
                let equal = match self.types.int(p.span) {
                    IntKind::U64 => Op::UInt {
                        op: UOp::Eq,
                        dst: t,
                        a: value,
                        b: t,
                    },
                    _ => Op::EqI {
                        dst: t,
                        a: value,
                        b: t,
                    },
                };
                self.emit(equal, p.span);
                fails.push(self.emit(Op::JumpIfFalse { cond: t, target: 0 }, p.span));
            }
            PatternKind::Str(s) => {
                let t = self.alloc();
                let index = self.compiler.literal(s);
                self.emit(Op::LoadStr { dst: t, index }, p.span);
                self.emit(
                    Op::EqS {
                        dst: t,
                        a: value,
                        b: t,
                    },
                    p.span,
                );
                fails.push(self.emit(Op::JumpIfFalse { cond: t, target: 0 }, p.span));
            }
            PatternKind::Bool(b) => {
                let op = if *b {
                    Op::JumpIfFalse {
                        cond: value,
                        target: 0,
                    }
                } else {
                    Op::JumpIfTrue {
                        cond: value,
                        target: 0,
                    }
                };
                fails.push(self.emit(op, p.span));
            }
            PatternKind::Variant {
                enum_name,
                variant,
                fields,
                ..
            } => {
                let tag = self.variant_tag(enum_name, variant);
                let t = self.alloc();
                self.emit(
                    Op::TestTag {
                        dst: t,
                        obj: value,
                        tag,
                    },
                    p.span,
                );
                fails.push(self.emit(Op::JumpIfFalse { cond: t, target: 0 }, p.span));
                for (i, sub) in fields.iter().enumerate() {
                    self.sub_pattern(sub, value, None, i, fails);
                }
            }
            PatternKind::Tuple(items) => {
                for (i, sub) in items.iter().enumerate() {
                    self.sub_pattern(sub, value, None, i, fails);
                }
            }
            PatternKind::Struct { name, fields, .. } => {
                let (_, names) = self.struct_def(name);
                for (field, _, sub) in fields {
                    let i = names
                        .iter()
                        .position(|n| n == field)
                        .expect("the type checker checks fields");
                    self.sub_pattern(sub, value, Some(name), i, fails);
                }
            }
        }
    }

    /// `a | b | c`: try each alternative in turn. Each binds the same names,
    /// so every name gets one register, and whichever alternative matches
    /// moves its values there.
    fn or_pattern(&mut self, alternatives: &[Pattern], value: Reg, fails: &mut Vec<usize>) {
        let mut names = Vec::new();
        pattern_bindings(&alternatives[0], &mut names);
        let slots: Vec<(Id, Reg)> = names.into_iter().map(|(n, _)| (n, self.alloc())).collect();
        let mut matched = Vec::new();
        for (i, alt) in alternatives.iter().enumerate() {
            let mark = self.mark();
            self.cur().scopes.push(Vec::new());
            let mut alt_fails = Vec::new();
            self.pattern(alt, value, &mut alt_fails);
            let locals = self.cur().scopes.pop().expect("the alternative's scope");
            for (name, slot) in &slots {
                let local = locals
                    .iter()
                    .find(|l| l.name == *name)
                    .expect("the checker makes every alternative bind the same names");
                self.emit(
                    Op::Move {
                        dst: *slot,
                        src: local.reg,
                    },
                    alt.span,
                );
            }
            self.release(mark);
            if i + 1 == alternatives.len() {
                fails.extend(alt_fails);
            } else {
                matched.push(self.emit(Op::Jump { target: 0 }, alt.span));
                for f in alt_fails {
                    self.patch(f);
                }
            }
        }
        for m in matched {
            self.patch(m);
        }
        for (name, slot) in slots {
            self.declare(name, slot, false);
        }
    }

    /// Match field `index` of the value in `obj` against `p`.
    fn sub_pattern(
        &mut self,
        p: &Pattern,
        obj: Reg,
        owner: Option<&Id>,
        index: usize,
        fails: &mut Vec<usize>,
    ) {
        match &p.kind {
            PatternKind::Wildcard => {}
            PatternKind::Error(_) => {
                unreachable!("the checker reports errors before anything is compiled")
            }
            // Read a bound field straight into its variable's register.
            PatternKind::Binding(var) => {
                let reg = self.alloc();
                self.get_field(reg, obj, owner, index as u16, p.span);
                self.bind(var, reg);
            }
            _ => {
                let reg = self.alloc();
                self.get_field(reg, obj, owner, index as u16, p.span);
                self.pattern(p, reg, fails);
            }
        }
    }

    /// Declare the variable a pattern binds, whose value is in `reg`. It
    /// can't be assigned to, so it never needs a cell.
    fn bind(&mut self, var: &Variable, reg: Reg) {
        self.declare(var.name.clone(), reg, false);
    }
}

/// `ranges` sorted, with those that overlap or touch made one.
fn merge_ranges(mut ranges: Vec<(u32, u32)>) -> Vec<(u32, u32)> {
    ranges.retain(|(start, end)| start < end);
    ranges.sort();
    let mut merged: Vec<(u32, u32)> = Vec::new();
    for (start, end) in ranges {
        match merged.last_mut() {
            Some(last) if start <= last.1 => last.1 = last.1.max(end),
            _ => merged.push((start, end)),
        }
    }
    merged
}

/// Turn every call whose result is returned right away (directly, or after
/// jumps, as at the end of an `if` branch) into a tail call.
fn mark_tail_calls(code: &mut [Op]) {
    for i in 0..code.len() {
        let Op::Call { dst, callee, argc } = code[i] else {
            continue;
        };
        let mut next = i + 1;
        // Bounded, in case of a jump cycle (an infinite loop has none
        // without a condition, but there's no need to rely on that).
        for _ in 0..code.len() {
            match code[next] {
                Op::Jump { target } => next = target as usize,
                Op::Return { src } if src == dst => {
                    code[i] = Op::TailCall { callee, argc };
                    break;
                }
                _ => break,
            }
        }
    }
}

/// Whether evaluating `e` certainly assigns to no variable.
fn is_simple(e: &Expr) -> bool {
    match &e.kind {
        Expression::Int(_)
        | Expression::Float(_)
        | Expression::String(_)
        | Expression::True
        | Expression::False
        | Expression::Void
        | Expression::Var(_)
        | Expression::Path(..) => true,
        Expression::Grouping(e) | Expression::Unary(_, e) | Expression::Field(e, ..) => {
            is_simple(e)
        }
        Expression::BinOp(l, _, r) => is_simple(l) && is_simple(r),
        _ => false,
    }
}

/// A function's parameters and return type as written, e.g. `(x: int) -> int`.
fn signature(params: &[Variable], rtype: Option<&Type>) -> String {
    let params: Vec<String> = params.iter().map(|p| p.to_string()).collect();
    match rtype {
        Some(t) => format!("({}) -> {t}", params.join(", ")),
        None => format!("({})", params.join(", ")),
    }
}

// ---- Captured variables ---------------------------------------------------------

/// The locals of a function (with these parameters and body) that closures
/// inside it capture. For a REPL input, top-level `let`s are globals and are
/// never captured.
///
/// This walks the body with the same scoping rules as the compiler, ahead of
/// compiling it, because a variable must go into a cell when it is declared,
/// before the closure that captures it is reached.
fn captured_locals(params: &[Variable], body: &Statement, repl: bool) -> HashSet<DeclKey> {
    let mut finder = CaptureFinder {
        scopes: vec![(
            0,
            params
                .iter()
                .map(|p| (p.name.clone(), decl_key(p)))
                .collect(),
        )],
        depth: 0,
        repl,
        captured: HashSet::new(),
    };
    finder.stmt(body);
    finder.captured
}

struct CaptureFinder {
    /// Lexical scopes, innermost last: the function nesting depth each
    /// belongs to, and the variables declared in it.
    scopes: Vec<(usize, Vec<(Id, DeclKey)>)>,
    /// How many closures deep the walk is.
    depth: usize,
    repl: bool,
    captured: HashSet<DeclKey>,
}

impl CaptureFinder {
    fn use_name(&mut self, name: &Id) {
        for (depth, vars) in self.scopes.iter().rev() {
            if let Some((_, key)) = vars.iter().rev().find(|(n, _)| n == name) {
                if *depth < self.depth {
                    self.captured.insert(*key);
                }
                return;
            }
        }
        // Not a local: a global, which needs no capturing.
    }

    fn scope<R>(&mut self, vars: Vec<(Id, DeclKey)>, f: impl FnOnce(&mut Self) -> R) -> R {
        self.scopes.push((self.depth, vars));
        let r = f(self);
        self.scopes.pop();
        r
    }

    fn stmt(&mut self, stmt: &Statement) {
        match stmt {
            Statement::Block(stmts, tail) => self.scope(Vec::new(), |s| {
                for stmt in stmts {
                    s.stmt(stmt);
                }
                if let Some(tail) = tail {
                    s.expr(tail);
                }
            }),
            Statement::Expr(e) => self.expr(e),
            Statement::Let { var, value, .. } => {
                let repl_global = self.repl && self.depth == 0 && self.scopes.len() == 1;
                // A closure is in the scope of its own name (see `let_`).
                let declare_first = value.is_closure() && !repl_global;
                if declare_first {
                    let key = decl_key(var);
                    self.scopes
                        .last_mut()
                        .unwrap()
                        .1
                        .push((var.name.clone(), key));
                }
                self.expr(value);
                if !repl_global && !declare_first {
                    let key = decl_key(var);
                    self.scopes
                        .last_mut()
                        .unwrap()
                        .1
                        .push((var.name.clone(), key));
                }
            }
            Statement::If(cond, body) | Statement::While(cond, body) => {
                self.expr(cond);
                self.stmt(body);
            }
            Statement::LetPattern { pattern, value, .. } => {
                self.expr(value);
                let mut vars = Vec::new();
                pattern_bindings(pattern, &mut vars);
                self.scopes.last_mut().unwrap().1.extend(vars);
            }
            Statement::For {
                pattern,
                iter,
                body,
            } => {
                self.expr(iter);
                let mut vars = Vec::new();
                pattern_bindings(pattern, &mut vars);
                self.scope(vars, |s| s.stmt(body));
            }
            Statement::Break(_) | Statement::Continue(_) => {}
            Statement::Return(value) => {
                if let Some(e) = value {
                    self.expr(e);
                }
            }
            Statement::Defer(body, _) => self.stmt(body),
        }
    }

    fn expr(&mut self, e: &Expr) {
        match &e.kind {
            Expression::Int(_)
            | Expression::Float(_)
            | Expression::String(_)
            | Expression::True
            | Expression::False
            | Expression::Void
            | Expression::Path(..) => {}
            Expression::Grouping(e)
            | Expression::Unary(_, e)
            | Expression::Field(e, ..)
            | Expression::Try(e) => self.expr(e),
            Expression::Error(es) | Expression::List(es) | Expression::Tuple(es) => {
                es.iter().for_each(|e| self.expr(e))
            }
            Expression::Template(parts) => {
                for part in parts {
                    if let TemplatePart::Expr(e) = part {
                        self.expr(e);
                    }
                }
            }
            Expression::Index(list, index) => {
                self.expr(list);
                self.expr(index);
            }
            Expression::StructLit { fields, base, .. } => {
                for f in fields {
                    self.expr(&f.value);
                }
                if let Some(b) = base {
                    self.expr(b);
                }
            }
            Expression::Match(scrutinee, arms) => {
                self.expr(scrutinee);
                for arm in arms {
                    let mut vars = Vec::new();
                    pattern_bindings(&arm.pattern, &mut vars);
                    self.scope(vars, |s| {
                        if let Some(g) = &arm.guard {
                            s.expr(g);
                        }
                        s.stmt(&arm.body);
                    });
                }
            }
            Expression::BinOp(l, _, r) => {
                self.expr(l);
                self.expr(r);
            }
            Expression::If(cond, then, otherwise) => {
                self.expr(cond);
                self.stmt(then);
                self.stmt(otherwise);
            }
            Expression::Var(name) => self.use_name(name),
            Expression::Assign(name, value) => {
                self.expr(value);
                self.use_name(name);
            }
            Expression::Call(callee, args) => {
                self.expr(callee);
                for a in args {
                    self.expr(a);
                }
            }
            Expression::Closure(params, _, body) => {
                self.depth += 1;
                let vars = params
                    .iter()
                    .map(|p| (p.name.clone(), decl_key(p)))
                    .collect();
                self.scope(vars, |s| s.stmt(body));
                self.depth -= 1;
            }
        }
    }
}

/// The variables a pattern binds, with their declaration keys.
fn pattern_bindings(p: &Pattern, out: &mut Vec<(Id, DeclKey)>) {
    match &p.kind {
        PatternKind::Binding(var) => out.push((var.name.clone(), decl_key(var))),
        PatternKind::Variant { fields, .. } => fields.iter().for_each(|f| pattern_bindings(f, out)),
        PatternKind::Struct { fields, .. } => {
            fields.iter().for_each(|(_, _, f)| pattern_bindings(f, out))
        }
        PatternKind::Error(subs) | PatternKind::Tuple(subs) => {
            subs.iter().for_each(|f| pattern_bindings(f, out))
        }
        // Every alternative binds the same names; the first's stand for them.
        PatternKind::Or(alternatives) => pattern_bindings(&alternatives[0], out),
        PatternKind::Wildcard
        | PatternKind::Int(_)
        | PatternKind::Str(_)
        | PatternKind::Bool(_)
        | PatternKind::Void => {}
    }
}

/// The check that follows an int instruction whose result, in `reg`, might
/// not be a value of the integer type `kind`, stopping the program with
/// `error` if it isn't; `None` for `int`, whose instructions check.
fn fit(reg: Reg, kind: IntKind, error: i64) -> Option<Op> {
    (kind.bits() < 64).then_some(Op::Fit {
        reg,
        bits: kind.bits(),
        signed: kind.signed(),
        error: error as u8,
    })
}

/// What follows an int instruction to keep only the bits of its result, in
/// `reg`, that the integer type `kind` has.
fn wrap(reg: Reg, kind: IntKind) -> Op {
    Op::Wrap {
        reg,
        bits: kind.bits(),
        signed: kind.signed(),
    }
}
