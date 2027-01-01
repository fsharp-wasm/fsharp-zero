enum Tree {
    Leaf,
    Node(Box<Tree>, Box<Tree>),
}

fn make(depth: u32) -> Tree {
    if depth == 0 { Tree::Leaf } else { Tree::Node(Box::new(make(depth - 1)), Box::new(make(depth - 1))) }
}

fn check(tree: &Tree) -> i32 {
    match tree {
        Tree::Leaf => 0,
        Tree::Node(l, r) => 1 + check(l) + check(r),
    }
}

fn main() {
    let deepest = 21;
    let long_lived = make(deepest);

    for depth in (4..=deepest).step_by(2) {
        let rounds = 1 << (deepest - depth + 4);
        let total: i32 = (0..rounds).map(|_| check(&make(depth))).sum();
        println!("{rounds} {depth} {total}");
    }

    println!("{}", check(&long_lived));
}
