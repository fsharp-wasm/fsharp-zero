enum List {
    Nil,
    Cons(i32, Box<List>),
}
use List::{Cons, Nil};

fn map(list: List, f: &impl Fn(i32) -> i32) -> List {
    match list {
        Nil => Nil,
        Cons(x, rest) => Cons(f(x), Box::new(map(*rest, f))),
    }
}

fn filter(list: List, f: &impl Fn(i32) -> bool) -> List {
    match list {
        Nil => Nil,
        Cons(x, rest) if f(x) => Cons(x, Box::new(filter(*rest, f))),
        Cons(_, rest) => filter(*rest, f),
    }
}

fn rev(mut list: List) -> List {
    let mut out = Nil;
    while let Cons(x, rest) = list {
        out = Cons(x, Box::new(out));
        list = *rest;
    }
    out
}

fn main() {
    let mut items = (0..100_000).rev().fold(Nil, |acc, x| Cons(x, Box::new(acc)));
    let mut total = 0;

    for round in 1..=300 {
        items = rev(filter(map(items, &|x| (x + round) % 1_000_003), &|x| x >= 0));
        if let Cons(head, _) = items {
            total = (total + head) % 1_000_003;
        }
    }

    let mut sum = 0;
    let mut rest = &items;
    while let Cons(x, next) = rest {
        sum = (sum + x) % 1_000_003;
        rest = next;
    }
    println!("{total} {sum}");
}
