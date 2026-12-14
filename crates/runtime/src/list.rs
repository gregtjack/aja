//! The VM's lists: persistent vectors, as in Clojure.
//!
//! A list is never changed once made; `push`, `set`, and `pop` make a new
//! list that shares most of its structure with the old one. The values are
//! kept in a tree with 32 children per node, and the last (up to) 32 in a
//! separate tail, so reading or replacing a value costs O(log₃₂ n) (at most
//! 7 steps for any list that fits in memory) and adding one to the end is
//! usually just a push onto the tail.
//!
//! Nodes are reference-counted and changed through [`Arc::make_mut`], so a
//! node only this list uses is changed in place, and a shared one is copied
//! first. Building a list from scratch therefore copies nothing.

use std::{
    mem::size_of,
    sync::{
        atomic::{AtomicU32, Ordering::Relaxed},
        Arc,
    },
};

use super::{heap::current_birth, value::Value};

const BITS: u32 = 5;
const WIDTH: usize = 1 << BITS;
const MASK: usize = WIDTH - 1;

#[derive(Clone)]
enum NodeKind {
    Branch(Vec<Arc<Node>>),
    Leaf(Vec<Value>),
}

struct Node {
    /// The collection cycle that last marked this node, or 0.
    mark: AtomicU32,
    /// The major cycle that last marked this node, or 0.
    major: AtomicU32,
    /// The birth cycle this node carries.
    born: AtomicU32,
    kind: NodeKind,
}

impl Clone for Node {
    fn clone(&self) -> Self {
        Node {
            mark: AtomicU32::new(0),
            major: AtomicU32::new(0),
            born: AtomicU32::new(current_birth()),
            kind: self.kind.clone(),
        }
    }
}

impl Node {
    fn branch(children: Vec<Arc<Node>>) -> Node {
        Node {
            mark: AtomicU32::new(0),
            major: AtomicU32::new(0),
            born: AtomicU32::new(current_birth()),
            kind: NodeKind::Branch(children),
        }
    }

    fn leaf(values: Vec<Value>) -> Node {
        Node {
            mark: AtomicU32::new(0),
            major: AtomicU32::new(0),
            born: AtomicU32::new(current_birth()),
            kind: NodeKind::Leaf(values),
        }
    }

    fn children(&self) -> &Vec<Arc<Node>> {
        match &self.kind {
            NodeKind::Branch(c) => c,
            NodeKind::Leaf(_) => unreachable!("a branch was expected"),
        }
    }

    fn children_mut(&mut self) -> &mut Vec<Arc<Node>> {
        match &mut self.kind {
            NodeKind::Branch(c) => c,
            NodeKind::Leaf(_) => unreachable!("a branch was expected"),
        }
    }

    fn values(&self) -> &Vec<Value> {
        match &self.kind {
            NodeKind::Leaf(v) => v,
            NodeKind::Branch(_) => unreachable!("a leaf was expected"),
        }
    }

    fn values_mut(&mut self) -> &mut Vec<Value> {
        match &mut self.kind {
            NodeKind::Leaf(v) => v,
            NodeKind::Branch(_) => unreachable!("a leaf was expected"),
        }
    }
}

#[derive(Clone)]
pub struct List {
    len: usize,
    /// How far to shift an index to find its child of the root.
    shift: u32,
    root: Arc<Node>,
    tail: Arc<Node>,
}

impl Default for List {
    fn default() -> Self {
        List {
            len: 0,
            shift: BITS,
            root: Arc::new(Node::branch(Vec::new())),
            tail: Arc::new(Node::leaf(Vec::new())),
        }
    }
}

impl FromIterator<Value> for List {
    fn from_iter<I: IntoIterator<Item = Value>>(values: I) -> Self {
        let mut list = List::default();
        for v in values {
            list.push(v);
        }
        list
    }
}

impl List {
    pub fn len(&self) -> usize {
        self.len
    }

    /// Whether it has no values.
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// The index of the first value in the tail.
    fn tail_offset(&self) -> usize {
        if self.len < WIDTH {
            0
        } else {
            ((self.len - 1) >> BITS) << BITS
        }
    }

    /// The leaf that holds index `i`, which is in the tree, not the tail.
    fn leaf(&self, i: usize) -> &Vec<Value> {
        let mut node = &self.root;
        let mut level = self.shift;
        while level > 0 {
            node = &node.children()[(i >> level) & MASK];
            level -= BITS;
        }
        node.values()
    }

    fn tail_values(&self) -> &Vec<Value> {
        self.tail.values()
    }

    fn tail_values_mut(&mut self) -> &mut Vec<Value> {
        Arc::make_mut(&mut self.tail).values_mut()
    }

    pub fn get(&self, i: usize) -> Option<&Value> {
        if i >= self.len {
            None
        } else if i >= self.tail_offset() {
            Some(&self.tail_values()[i & MASK])
        } else {
            Some(&self.leaf(i)[i & MASK])
        }
    }

    pub fn push(&mut self, value: Value) {
        if self.len - self.tail_offset() < WIDTH {
            self.tail_values_mut().push(value);
            self.len += 1;
            return;
        }
        // The tail is full: move it into the tree.
        let full = std::mem::replace(&mut self.tail, Arc::new(Node::leaf(vec![value])));
        let leaf = if Arc::strong_count(&full) == 1 {
            full
        } else {
            Arc::new(Node::leaf(full.values().clone()))
        };
        if (self.len >> BITS) > (1 << self.shift) {
            // The tree is full too: add a level.
            let old = std::mem::replace(&mut self.root, Arc::new(Node::branch(Vec::new())));
            let path = new_path(self.shift, leaf);
            *Arc::make_mut(&mut self.root).children_mut() = vec![old, path];
            self.shift += BITS;
        } else {
            push_tail(self.len, self.shift, &mut self.root, leaf);
        }
        self.len += 1;
    }

    /// Replace the value at `i`, which must be in range.
    pub fn set(&mut self, i: usize, value: Value) {
        assert!(i < self.len, "index in range");
        if i >= self.tail_offset() {
            self.tail_values_mut()[i & MASK] = value;
            return;
        }
        let mut node = Arc::make_mut(&mut self.root);
        let mut level = self.shift;
        while level > 0 {
            let child = &mut node.children_mut()[(i >> level) & MASK];
            node = Arc::make_mut(child);
            level -= BITS;
        }
        node.values_mut()[i & MASK] = value;
    }

    /// Remove the last value, if there is one.
    pub fn pop(&mut self) {
        match self.len {
            0 => return,
            1 => {
                *self = List::default();
                return;
            }
            _ => {}
        }
        if self.len - self.tail_offset() > 1 {
            self.tail_values_mut().pop();
            self.len -= 1;
            return;
        }
        // The tail empties: the last leaf of the tree becomes the tail.
        let new_tail = self.leaf(self.len - 2).clone();
        let root = pop_tail(self.len, self.shift, &self.root)
            .unwrap_or_else(|| Arc::new(Node::branch(Vec::new())));
        self.root = root;
        if self.shift > BITS && self.root.children().len() == 1 {
            self.root = self.root.children()[0].clone();
            self.shift -= BITS;
        }
        self.tail = Arc::new(Node::leaf(new_tail));
        self.len -= 1;
    }

    /// Every value, in order.
    pub fn iter(&self) -> impl Iterator<Item = &Value> {
        (0..self.len).map(|i| self.get(i).expect("index in range"))
    }

    /// The bytes of the nodes no other list shares: roughly what making this
    /// list from the one it came from cost. A node only this list holds is
    /// counted, and so are the nodes below it that only it holds; a shared
    /// node belongs to another list as well, as does everything below it.
    pub fn unshared_bytes(&self) -> usize {
        fn node(n: &Arc<Node>) -> usize {
            if Arc::strong_count(n) > 1 {
                return 0;
            }
            match &n.kind {
                NodeKind::Branch(children) => {
                    children.len() * size_of::<Arc<Node>>()
                        + children.iter().map(node).sum::<usize>()
                }
                NodeKind::Leaf(values) => values.len() * size_of::<Value>(),
            }
        }
        let tail = if Arc::strong_count(&self.tail) > 1 {
            0
        } else {
            self.tail_values().len() * size_of::<Value>()
        };
        node(&self.root) + tail
    }

    /// Call `f` with the values in this list's nodes that weren't already
    /// marked with `cycle`, adding the marks, and return the bytes those
    /// nodes use. The collector marks lists with this, so the nodes that
    /// versions of a list share are visited, and counted, once.
    pub fn visit_unseen(&self, cycle: u32, born_from: u32, mut f: impl FnMut(&Value)) -> usize {
        fn visit(n: &Arc<Node>, cycle: u32, born_from: u32, f: &mut impl FnMut(&Value)) -> usize {
            if n.born.load(Relaxed) < born_from || n.mark.swap(cycle, Relaxed) == cycle {
                return 0;
            }
            match &n.kind {
                NodeKind::Branch(children) => {
                    children.len() * size_of::<Arc<Node>>()
                        + children
                            .iter()
                            .map(|c| visit(c, cycle, born_from, f))
                            .sum::<usize>()
                }
                NodeKind::Leaf(values) => {
                    values.iter().for_each(&mut *f);
                    values.len() * size_of::<Value>()
                }
            }
        }
        let mut bytes = visit(&self.root, cycle, born_from, &mut f);
        if self.tail.born.load(Relaxed) >= born_from && self.tail.mark.swap(cycle, Relaxed) != cycle
        {
            self.tail_values().iter().for_each(f);
            bytes += self.tail_values().len() * size_of::<Value>();
        }
        bytes
    }

    /// Call `f` with the values in nodes not yet marked with major cycle
    /// `color`, and return the bytes of those nodes.
    pub fn visit_major(&self, color: u32, mut f: impl FnMut(&Value)) -> usize {
        fn visit(n: &Arc<Node>, color: u32, f: &mut impl FnMut(&Value)) -> usize {
            if n.major.swap(color, Relaxed) == color {
                return 0;
            }
            match &n.kind {
                NodeKind::Branch(children) => {
                    children.len() * size_of::<Arc<Node>>()
                        + children.iter().map(|c| visit(c, color, f)).sum::<usize>()
                }
                NodeKind::Leaf(values) => {
                    values.iter().for_each(&mut *f);
                    values.len() * size_of::<Value>()
                }
            }
        }
        let mut bytes = visit(&self.root, color, &mut f);
        if self.tail.major.swap(color, Relaxed) != color {
            self.tail_values().iter().for_each(f);
            bytes += self.tail_values().len() * size_of::<Value>();
        }
        bytes
    }

    /// Call `f` with every value, faster than [`List::iter`].
    pub fn for_each(&self, mut f: impl FnMut(&Value)) {
        fn visit(node: &Node, f: &mut impl FnMut(&Value)) {
            match &node.kind {
                NodeKind::Branch(children) => children.iter().for_each(|c| visit(c, f)),
                NodeKind::Leaf(values) => values.iter().for_each(&mut *f),
            }
        }
        visit(&self.root, &mut f);
        self.tail_values().iter().for_each(f);
    }
}

/// A chain of branches down to `leaf`, from a node at `level`.
fn new_path(level: u32, leaf: Arc<Node>) -> Arc<Node> {
    if level == 0 {
        leaf
    } else {
        Arc::new(Node::branch(vec![new_path(level - BITS, leaf)]))
    }
}

/// Add `leaf` to the tree under `parent` (at `level`), for a list of `len`
/// values whose full tail `leaf` was.
fn push_tail(len: usize, level: u32, parent: &mut Arc<Node>, leaf: Arc<Node>) {
    let index = ((len - 1) >> level) & MASK;
    let children = Arc::make_mut(parent).children_mut();
    if level == BITS {
        children.push(leaf);
    } else if index < children.len() {
        push_tail(len, level - BITS, &mut children[index], leaf);
    } else {
        children.push(new_path(level - BITS, leaf));
    }
}

/// `node` (at `level`) without the tree's last leaf, for a list of `len`
/// values, or `None` if nothing would be left.
fn pop_tail(len: usize, level: u32, node: &Arc<Node>) -> Option<Arc<Node>> {
    let index = ((len - 2) >> level) & MASK;
    let children = node.children();
    if level > BITS {
        let child = pop_tail(len, level - BITS, &children[index]);
        if child.is_none() && index == 0 {
            return None;
        }
        let mut kept = children[..index].to_vec();
        kept.extend(child);
        Some(Arc::new(Node::branch(kept)))
    } else if index == 0 {
        None
    } else {
        Some(Arc::new(Node::branch(children[..index].to_vec())))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn int(v: &Value) -> i64 {
        match v {
            Value::Int(i) => *i,
            _ => panic!("not an int"),
        }
    }

    fn ints(list: &List) -> Vec<i64> {
        let mut out = Vec::new();
        list.for_each(|v| out.push(int(v)));
        assert_eq!(out, list.iter().map(int).collect::<Vec<_>>());
        out
    }

    #[test]
    fn grows_and_shrinks_through_every_level() {
        // Past one leaf, one full branch (32 * 32), and into a third level.
        let n = 32 * 32 * 2 + 70;
        let mut list = List::default();
        for i in 0..n {
            list.push(Value::Int(i));
            assert_eq!(list.len(), i as usize + 1);
        }
        assert_eq!(ints(&list), (0..n).collect::<Vec<_>>());
        for i in (0..n).rev() {
            assert_eq!(int(list.get(i as usize).unwrap()), i);
            list.pop();
            assert_eq!(list.len(), i as usize);
            if i % 97 == 0 {
                assert_eq!(ints(&list), (0..i).collect::<Vec<_>>());
            }
        }
        assert!(list.get(0).is_none());
        list.pop();
        assert_eq!(list.len(), 0);
    }

    #[test]
    fn versions_are_independent() {
        let base: List = (0..1000).map(Value::Int).collect();
        let mut changed = base.clone();
        changed.set(5, Value::Int(-1));
        changed.set(999, Value::Int(-2));
        changed.push(Value::Int(1000));
        let mut shorter = base.clone();
        for _ in 0..40 {
            shorter.pop();
        }
        assert_eq!(ints(&base), (0..1000).collect::<Vec<_>>());
        assert_eq!(int(changed.get(5).unwrap()), -1);
        assert_eq!(int(changed.get(999).unwrap()), -2);
        assert_eq!(changed.len(), 1001);
        assert_eq!(ints(&shorter), (0..960).collect::<Vec<_>>());
    }

    #[test]
    fn versions_count_only_what_they_dont_share() {
        let base: List = (0..10_000).map(Value::Int).collect();
        // Nothing else holds its nodes.
        let all = base.unshared_bytes();
        assert!(all >= 10_000 * size_of::<Value>(), "{all}");
        // A version made by replacing one value copies one path from the root.
        let mut changed = base.clone();
        changed.set(5, Value::Int(-1));
        let path = changed.unshared_bytes();
        assert!(path < 4 * 32 * size_of::<Value>(), "{path}");
        // Marking both visits each shared node once.
        let (mut a, mut b) = (0, 0);
        let first = base.visit_unseen(1, 0, |_| a += 1);
        let second = changed.visit_unseen(1, 0, |_| b += 1);
        assert_eq!((a, first), (10_000, all));
        assert!(b <= 64 && second <= path, "{b} values, {second} bytes");
    }
}
