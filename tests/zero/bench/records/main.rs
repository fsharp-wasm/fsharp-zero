#[derive(Clone, Copy)]
struct Particle {
    x: f64,
    y: f64,
    vx: f64,
    vy: f64,
}

fn main() {
    let mut particles: Vec<Particle> =
        (0..100_000).map(|i| Particle { x: i as f64, y: 0.0, vx: (i % 7) as f64, vy: 1.0 }).collect();
    for _ in 0..100 {
        for p in &mut particles {
            *p = Particle { x: p.x + p.vx * 0.5, y: p.y + p.vy * 0.5, vy: p.vy - 0.25, ..*p };
        }
    }
    let total: f64 = particles.iter().fold(0.0, |a, p| a + p.x + p.y);
    println!("{}", total as i64);
}
