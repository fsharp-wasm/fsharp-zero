package main

import "fmt"

type Tree struct{ left, right *Tree }

func make_(depth int) *Tree {
	if depth == 0 {
		return nil
	}
	return &Tree{make_(depth - 1), make_(depth - 1)}
}

func check(t *Tree) int {
	if t == nil {
		return 0
	}
	return 1 + check(t.left) + check(t.right)
}

func main() {
	const deepest = 21
	longLived := make_(deepest)

	for depth := 4; depth <= deepest; depth += 2 {
		rounds := 1 << (deepest - depth + 4)
		total := 0
		for i := 0; i < rounds; i++ {
			total += check(make_(depth))
		}
		fmt.Println(rounds, depth, total)
	}

	fmt.Println(check(longLived))
}
