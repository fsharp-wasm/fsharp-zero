package main

import "fmt"

type Tree struct {
	red         bool
	left        *Tree
	key         int
	right       *Tree
}

func isRed(t *Tree) bool { return t != nil && t.red }

func rebuilt(a *Tree, x int, b *Tree, y int, c *Tree, z int, d *Tree) *Tree {
	return &Tree{true, &Tree{false, a, x, b}, y, &Tree{false, c, z, d}}
}

func balance(red bool, l *Tree, k int, r *Tree) *Tree {
	if !red {
		if isRed(l) {
			if m := l.left; isRed(m) {
				return rebuilt(m.left, m.key, m.right, l.key, l.right, k, r)
			}
			if m := l.right; isRed(m) {
				return rebuilt(l.left, l.key, m.left, m.key, m.right, k, r)
			}
		}
		if isRed(r) {
			if m := r.left; isRed(m) {
				return rebuilt(l, k, m.left, m.key, m.right, r.key, r.right)
			}
			if m := r.right; isRed(m) {
				return rebuilt(l, k, r.left, r.key, m.left, m.key, m.right)
			}
		}
	}
	return &Tree{red, l, k, r}
}

func ins(key int, t *Tree) *Tree {
	switch {
	case t == nil:
		return &Tree{true, nil, key, nil}
	case key < t.key:
		return balance(t.red, ins(key, t.left), t.key, t.right)
	case key > t.key:
		return balance(t.red, t.left, t.key, ins(key, t.right))
	}
	return t
}

func insert(key int, t *Tree) *Tree {
	n := ins(key, t)
	return &Tree{false, n.left, n.key, n.right}
}

func sum(state int, t *Tree) int {
	if t == nil {
		return state
	}
	return sum((sum(state, t.left)+t.key)%1000003, t.right)
}

func main() {
	var tree *Tree
	var kept []*Tree

	for i := 1; i <= 1000000; i++ {
		tree = insert((i*7919)%1000003, tree)
		if i%100000 == 0 {
			kept = append(kept, tree)
		}
	}

	fmt.Println(sum(0, tree))
	for i := len(kept) - 1; i >= 0; i-- {
		fmt.Println(sum(0, kept[i]))
	}
}
