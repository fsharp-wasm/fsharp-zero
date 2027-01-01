use std::cell::RefCell;
use std::rc::{Rc, Weak};

/// the ring's closing edges are weak, as a Rust program has to write it: nothing collects a strong cycle
struct Node {
    value: i32,
    next: RefCell<Option<Rc<Node>>>,
    wrap: RefCell<Weak<Node>>,
    back: RefCell<Weak<Node>>,
}

fn node(value: i32) -> Rc<Node> {
    Rc::new(Node { value, next: RefCell::new(None), wrap: RefCell::new(Weak::new()), back: RefCell::new(Weak::new()) })
}

fn ring(first: i32, size: i32) -> Rc<Node> {
    let head = node(first);
    let mut last = head.clone();
    for i in 1..size {
        let next = node(first + i);
        *next.back.borrow_mut() = Rc::downgrade(&last);
        *last.next.borrow_mut() = Some(next.clone());
        last = next;
    }
    *last.wrap.borrow_mut() = Rc::downgrade(&head);
    *head.back.borrow_mut() = Rc::downgrade(&last);
    head
}

fn walk(from: &Rc<Node>, steps: i32) -> i32 {
    let mut node = from.clone();
    let mut total = 0;
    for _ in 0..steps {
        total = (total + node.value) % 1_000_003;
        let next = node.next.borrow().clone().or_else(|| node.wrap.borrow().upgrade());
        node = next.unwrap();
    }
    total
}

fn main() {
    let kept = ring(0, 1000);
    let mut total = 0;
    for round in 1..=1_000_000 {
        total = (total + walk(&ring(round, 5), 7)) % 1_000_003;
    }
    println!("{total} {}", walk(&kept, 3000));
}
