//! Exclusive wall time by function and by call path across all VM tasks.

use std::{
    collections::HashMap,
    fmt::Write,
    sync::Arc,
    time::{Duration, Instant},
};

use super::{Compiled, Proto, RuntimeError, Stack, Value, Vm};
use crate::diagnostic::Files;

#[derive(Default)]
struct Counts {
    calls: u64,
    instructions: u64,
    time: Duration,
}

fn ms(time: Duration) -> f64 {
    time.as_secs_f64() * 1000.0
}

fn html_text(text: &str) -> String {
    text.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
}

struct Row<'a> {
    key: usize,
    name: &'a str,
    location: String,
    percent: f64,
    counts: &'a Counts,
}

// Keep deep recursion bounded. Work below this depth is included in the
// last visible frame, but still counted individually in the flat table.
const MAX_DEPTH: usize = 128;

#[derive(Default)]
struct Node {
    parent: usize,
    function: usize,
    time: Duration,
}

/// One run, including work done before a runtime error.
pub struct Profile {
    // The program owns all protos for the duration of the run. Different
    // closures over the same code share a row, even across tasks.
    functions: HashMap<usize, (Arc<Proto>, Counts)>,
    // Parents precede their children. Node zero is the common task root.
    nodes: Vec<Node>,
    paths: HashMap<(usize, usize), usize>,
    truncated: bool,
    current: Option<(usize, usize)>,
    since: Instant,
    instructions: u64,
    scheduler: Duration,
    pub(super) collections: usize,
    pub(super) gc_time: Duration,
    tasks: usize,
    heap_bytes: usize,
}

impl Vm {
    /// Profile execution from entry to `main` through the last task.
    pub fn profile_program(
        &mut self,
        program: &Compiled,
    ) -> (Result<Value, RuntimeError>, Profile) {
        self.load_program(program);
        self.profile = Some(Box::new(Profile {
            functions: HashMap::new(),
            nodes: vec![Node::default()],
            paths: HashMap::new(),
            truncated: false,
            current: None,
            since: Instant::now(),
            instructions: 0,
            scheduler: Duration::ZERO,
            collections: 0,
            gc_time: Duration::ZERO,
            tasks: 0,
            heap_bytes: 0,
        }));
        let result = self.run_main(program);
        let mut profile = self.profile.take().unwrap();
        profile.switch(None);
        profile.heap_bytes = self.heap.bytes();
        (result, *profile)
    }
}

impl Profile {
    pub(super) fn call(&mut self, stack: &mut Stack) {
        let proto = &stack.frames.last().unwrap().proto;
        let function = Arc::as_ptr(proto) as usize;
        let (_, counts) = self
            .functions
            .entry(function)
            .or_insert_with(|| (proto.clone(), Counts::default()));
        counts.calls += 1;
        if stack.frames.len() > MAX_DEPTH {
            self.truncated = true;
            return;
        }
        let parent = stack.profile_node;
        stack.profile_node = *self.paths.entry((parent, function)).or_insert_with(|| {
            let index = self.nodes.len();
            self.nodes.push(Node {
                parent,
                function,
                time: Duration::ZERO,
            });
            index
        });
    }

    pub(super) fn leave(&self, stack: &mut Stack) {
        if stack.frames.len() <= MAX_DEPTH {
            stack.profile_node = self.nodes[stack.profile_node].parent;
        }
    }

    pub(super) fn spawn(&mut self, stack: &mut Stack) {
        self.tasks += 1;
        self.call(stack);
    }

    // Only read the clock and look up the counters when the executing
    // call path changes.
    #[inline]
    pub(super) fn instruction(&mut self, proto: &Arc<Proto>, node: usize) {
        let key = Some((Arc::as_ptr(proto) as usize, node));
        if self.current != key {
            self.switch(key);
        }
        self.instructions += 1;
    }

    pub(super) fn switch(&mut self, next: Option<(usize, usize)>) {
        let now = Instant::now();
        let elapsed = now.duration_since(self.since);
        if let Some((key, node)) = self.current {
            self.nodes[node].time += elapsed;
            let (_, counts) = self.functions.get_mut(&key).unwrap();
            counts.time += elapsed;
            counts.instructions += self.instructions;
        } else {
            self.scheduler += elapsed;
        }
        self.instructions = 0;
        self.since = now;
        self.current = next;
    }

    fn totals(&self) -> (Duration, u64) {
        self.functions
            .values()
            .fold((self.scheduler, 0), |(time, instructions), (_, c)| {
                (time + c.time, instructions + c.instructions)
            })
    }

    /// Hottest functions first, with the location of their first instruction.
    fn rows<'a>(&'a self, files: &'a Files, total: Duration) -> impl Iterator<Item = Row<'a>> {
        let mut rows: Vec<_> = self.functions.values().collect();
        rows.sort_by_key(|(proto, counts)| {
            let at = proto.spans[0].start;
            (std::cmp::Reverse(counts.time), at.source, at.pos)
        });
        rows.into_iter().map(move |(proto, counts)| {
            let at = proto.spans[0].start;
            Row {
                key: Arc::as_ptr(proto) as usize,
                name: proto.name.as_deref().unwrap_or("<closure>"),
                location: format!("{}:{}:{}", files.path(at.source), at.line, at.col),
                percent: 100.0 * counts.time.as_nanos() as f64 / total.as_nanos().max(1) as f64,
                counts,
            }
        })
    }

    pub fn render(&self, files: &Files) -> String {
        let (total, instructions) = self.totals();
        let mut out = format!(
            "VM profile: {:.3} ms, {instructions} instructions | Tasks spawned: {}\n\
             Scheduler/wait: {:.3} ms | GC cycles: {} ({:.3} ms) | Heap at end: {} bytes\n",
            ms(total),
            self.tasks,
            ms(self.scheduler),
            self.collections,
            ms(self.gc_time),
            self.heap_bytes
        );
        writeln!(
            out,
            "{:>7} {:>12} {:>12} {:>14}  function",
            "self %", "self ms", "calls", "instructions"
        )
        .unwrap();
        for row in self.rows(files, total) {
            writeln!(
                out,
                "{:7.2} {:12.3} {:12} {:14}  {} ({})",
                row.percent,
                ms(row.counts.time),
                row.counts.calls,
                row.counts.instructions,
                row.name,
                row.location
            )
            .unwrap();
        }
        out
    }

    /// Embed data separately from the precompiled Svelte UI. Escape `<` so
    /// a file name can never end the JSON script element early.
    pub fn render_html(&self, files: &Files) -> String {
        use serde_json::json;

        let (total, instructions) = self.totals();
        let program = files.path(super::Source::MAIN);
        let mut indices = HashMap::new();
        let mut rows = Vec::new();
        for row in self.rows(files, total) {
            indices.insert(row.key, rows.len());
            rows.push(json!({
                "name": row.name, "location": row.location, "percent": row.percent,
                "ms": ms(row.counts.time), "calls": row.counts.calls,
                "instructions": row.counts.instructions,
            }));
        }
        let paths: Vec<_> = self.nodes[1..]
            .iter()
            .map(|node| (node.parent, indices[&node.function], ms(node.time)))
            .collect();
        let data = json!({
            "program": program, "total": ms(total), "instructions": instructions,
            "tasks": self.tasks, "scheduler": ms(self.scheduler), "collections": self.collections,
            "gc": ms(self.gc_time), "heap": self.heap_bytes,
            "depthLimit": self.truncated.then_some(MAX_DEPTH), "rows": rows, "paths": paths,
        });
        format!(
            include_str!("../../profile-ui/index.html"),
            program = html_text(program),
            data = data.to_string().replace('<', "\\u003c"),
            css = include_str!("../../profile-ui/profile.css"),
            script = include_str!("../../profile-ui/bundle.js"),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn paths_distinguish_callers_and_fold_tail_recursion() {
        let source = "
            fn leaf(n: int) -> int { if n == 0 { 1 } else { leaf(n - 1) } }
            fn left() -> int { leaf(200) + leaf(2) }
            fn right() -> int { leaf(3) + 1 }
            fn main() -> int { left() + right() }
        ";
        let files: HashMap<String, String> = [("main.aja".into(), source.into())].into();
        let (_, program) = crate::module::build(&files, "main.aja");
        let (result, profile) = Vm::new().profile_program(&program.unwrap());
        assert!(matches!(result, Ok(Value::Int(4))));
        let name = |node: &Node| profile.functions[&node.function].0.name.as_deref().unwrap();
        let mut callers: Vec<_> = profile.nodes[1..]
            .iter()
            .filter(|node| name(node) == "leaf")
            .map(|node| name(&profile.nodes[node.parent]))
            .collect();
        callers.sort();
        assert_eq!(callers, ["left", "right"]);
        assert!(!profile.truncated);
        let active: Duration = profile.nodes.iter().map(|node| node.time).sum();
        assert_eq!(active + profile.scheduler, profile.totals().0);
    }
}
