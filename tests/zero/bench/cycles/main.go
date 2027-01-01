package main

import "fmt"

type Node struct {
	value      int
	next, back *Node
}

func ring(first, size int) *Node {
	head := &Node{value: first}
	last := head
	for i := 1; i < size; i++ {
		next := &Node{value: first + i, back: last}
		last.next = next
		last = next
	}
	last.next = head
	head.back = last
	return head
}

func walk(from *Node, steps int) int {
	total := 0
	for i := 0; i < steps; i++ {
		total = (total + from.value) % 1000003
		from = from.next
	}
	return total
}

func main() {
	kept := ring(0, 1000)
	total := 0
	for round := 1; round <= 1000000; round++ {
		total = (total + walk(ring(round, 5), 7)) % 1000003
	}
	fmt.Println(total, walk(kept, 3000))
}
