fn main() {
    let mut total = 0usize;
    for round in 1..=40 {
        let names: Vec<String> = (1..=20000).map(|i| format!("item-{}", i * round)).collect();
        for part in names.join(",").split(',').map(str::to_owned).collect::<Vec<_>>() {
            total = (total + part.len() + part.ends_with('7') as usize) % 1_000_003;
        }
    }
    println!("{total}");
}
