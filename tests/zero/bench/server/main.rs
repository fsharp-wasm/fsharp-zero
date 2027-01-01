use std::time::Instant;

enum Tree {
    Leaf,
    Node(Box<Tree>, i32, Box<Tree>),
}

fn make(depth: u32, key: i32) -> Tree {
    if depth == 0 {
        Tree::Leaf
    } else {
        Tree::Node(Box::new(make(depth - 1, 2 * key)), key, Box::new(make(depth - 1, 2 * key + 1)))
    }
}

fn sum(tree: &Tree) -> i32 {
    match tree {
        Tree::Leaf => 0,
        Tree::Node(l, k, r) => (sum(l) + k + sum(r)) % 1_000_003,
    }
}

struct Session {
    id: i32,
    headers: Vec<(i32, i32)>,
    data: Tree,
}

fn request(i: i32) -> Session {
    Session {
        id: i,
        headers: (1..=20).map(|h| (h, i + h)).collect(),
        data: make(if i % 1000 == 0 { 14 } else { 3 }, i % 100),
    }
}

fn main() {
    let mut cache: Vec<Option<Session>> = (0..20000).map(|_| None).collect();
    let mut latencies = vec![0u32; 1_000_000];
    let mut total = 0;
    let requests = 200_000;

    for i in 1..=requests {
        let start = Instant::now();
        let session = request(i);
        let old = cache[(i * 7) as usize % 20000].as_ref().map_or(0, |s| s.id);
        total = (total + sum(&session.data) + session.headers.iter().map(|h| h.1).sum::<i32>() % 1000 + old % 1000) % 1_000_003;
        cache[i as usize % 20000] = Some(session);
        let micros = start.elapsed().as_micros() as usize;
        let slot = micros.min(latencies.len() - 1);
        latencies[slot] += 1;
    }

    let (mut seen, mut p999, mut longest) = (0, None, 0);
    for (micros, &n) in latencies.iter().enumerate() {
        seen += n;
        if p999.is_none() && seen >= (requests - requests / 1000) as u32 {
            p999 = Some(micros);
        }
        if n > 0 {
            longest = micros;
        }
    }
    println!("{total}");
    eprintln!("latency {} {longest}", p999.unwrap_or(0));
}
