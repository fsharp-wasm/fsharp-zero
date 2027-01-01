package main

import "fmt"

type Particle struct{ x, y, vx, vy float64 }

func main() {
	particles := make([]Particle, 100000)
	for i := range particles {
		particles[i] = Particle{float64(i), 0, float64(i % 7), 1}
	}
	for step := 0; step < 100; step++ {
		for i, p := range particles {
			particles[i] = Particle{p.x + p.vx*0.5, p.y + p.vy*0.5, p.vx, p.vy - 0.25}
		}
	}
	total := 0.0
	for _, p := range particles {
		total += p.x
		total += p.y
	}
	fmt.Println(int64(total))
}
