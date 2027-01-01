package main

import "fmt"

type List struct {
	head int32
	tail *List
}

func mapped(l *List, f func(int32) int32) *List {
	if l == nil {
		return nil
	}
	return &List{f(l.head), mapped(l.tail, f)}
}

func filtered(l *List, f func(int32) bool) *List {
	if l == nil {
		return nil
	}
	if f(l.head) {
		return &List{l.head, filtered(l.tail, f)}
	}
	return filtered(l.tail, f)
}

func rev(l *List) *List {
	var out *List
	for ; l != nil; l = l.tail {
		out = &List{l.head, out}
	}
	return out
}

func main() {
	var items *List
	for x := int32(99999); x >= 0; x-- {
		items = &List{x, items}
	}
	total := int32(0)

	for round := int32(1); round <= 300; round++ {
		items = rev(filtered(mapped(items, func(x int32) int32 { return (x + round) % 1000003 }), func(x int32) bool { return x >= 0 }))
		total = (total + items.head) % 1000003
	}

	sum := int32(0)
	for l := items; l != nil; l = l.tail {
		sum = (sum + l.head) % 1000003
	}
	fmt.Println(total, sum)
}
