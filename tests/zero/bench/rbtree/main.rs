use std::rc::Rc;

#[derive(Clone, Copy, PartialEq)]
enum Color {
    Red,
    Black,
}
use Color::{Black, Red};

struct Node(Color, Tree, i32, Tree);
type Tree = Option<Rc<Node>>;

fn node(c: Color, l: Tree, k: i32, r: Tree) -> Tree {
    Some(Rc::new(Node(c, l, k, r)))
}

fn red(t: &Tree) -> Option<&Node> {
    t.as_deref().filter(|n| n.0 == Red)
}

fn rebuilt(a: Tree, x: i32, b: Tree, y: i32, c: Tree, z: i32, d: Tree) -> Tree {
    node(Red, node(Black, a, x, b), y, node(Black, c, z, d))
}

fn balance(color: Color, l: Tree, k: i32, r: Tree) -> Tree {
    if color == Black {
        if let Some(n) = red(&l) {
            if let Some(m) = red(&n.1) {
                return rebuilt(m.1.clone(), m.2, m.3.clone(), n.2, n.3.clone(), k, r);
            }
            if let Some(m) = red(&n.3) {
                return rebuilt(n.1.clone(), n.2, m.1.clone(), m.2, m.3.clone(), k, r);
            }
        }
        if let Some(n) = red(&r) {
            if let Some(m) = red(&n.1) {
                return rebuilt(l, k, m.1.clone(), m.2, m.3.clone(), n.2, n.3.clone());
            }
            if let Some(m) = red(&n.3) {
                return rebuilt(l, k, n.1.clone(), n.2, m.1.clone(), m.2, m.3.clone());
            }
        }
    }
    node(color, l, k, r)
}

fn go(key: i32, tree: &Tree) -> Tree {
    match tree.as_deref() {
        None => node(Red, None, key, None),
        Some(Node(c, l, k, r)) => {
            if key < *k {
                balance(*c, go(key, l), *k, r.clone())
            } else if key > *k {
                balance(*c, l.clone(), *k, go(key, r))
            } else {
                tree.clone()
            }
        }
    }
}

fn insert(key: i32, tree: &Tree) -> Tree {
    go(key, tree).and_then(|n| node(Black, n.1.clone(), n.2, n.3.clone()))
}

fn sum(state: i32, tree: &Tree) -> i32 {
    match tree.as_deref() {
        None => state,
        Some(Node(_, l, k, r)) => sum((sum(state, l) + k) % 1_000_003, r),
    }
}

fn main() {
    let mut tree: Tree = None;
    let mut kept = Vec::new();

    for i in 1..=1_000_000i64 {
        tree = insert(((i * 7919) % 1_000_003) as i32, &tree);
        if i % 100_000 == 0 {
            kept.push(tree.clone());
        }
    }

    for snapshot in std::iter::once(&tree).chain(kept.iter().rev()) {
        println!("{}", sum(0, snapshot));
    }
}
