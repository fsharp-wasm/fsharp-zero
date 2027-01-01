package main

import (
	"fmt"
	"os"
	"time"
)

type Tree struct {
	left  *Tree
	key   int
	right *Tree
}

func make_(depth, key int) *Tree {
	if depth == 0 {
		return nil
	}
	return &Tree{make_(depth-1, 2*key), key, make_(depth-1, 2*key+1)}
}

func sum(t *Tree) int {
	if t == nil {
		return 0
	}
	return (sum(t.left) + t.key + sum(t.right)) % 1000003
}

type Header struct{ name, value int }

type Session struct {
	id      int
	headers []Header
	data    *Tree
}

func request(i int) *Session {
	headers := make([]Header, 0, 20)
	for h := 1; h <= 20; h++ {
		headers = append(headers, Header{h, i + h})
	}
	depth := 3
	if i%1000 == 0 {
		depth = 14
	}
	return &Session{i, headers, make_(depth, i%100)}
}

func main() {
	cache := make([]*Session, 20000)
	latencies := make([]int, 1000000)
	total := 0
	const requests = 200000

	for i := 1; i <= requests; i++ {
		start := time.Now()
		session := request(i)
		old := 0
		if s := cache[(i*7)%len(cache)]; s != nil {
			old = s.id
		}
		headers := 0
		for _, h := range session.headers {
			headers += h.value
		}
		total = (total + sum(session.data) + headers%1000 + old%1000) % 1000003
		cache[i%len(cache)] = session
		micros := int(time.Since(start).Microseconds())
		latencies[min(micros, len(latencies)-1)]++
	}

	seen, p999, longest := 0, -1, 0
	for micros, n := range latencies {
		seen += n
		if p999 < 0 && seen >= requests-requests/1000 {
			p999 = micros
		}
		if n > 0 {
			longest = micros
		}
	}
	fmt.Println(total)
	fmt.Fprintln(os.Stderr, "latency", p999, longest)
}
