package main

import (
	"fmt"
	"strconv"
	"strings"
)

func main() {
	total := 0
	for round := 1; round <= 40; round++ {
		names := make([]string, 20000)
		for i := range names {
			names[i] = "item-" + strconv.Itoa((i+1)*round)
		}
		for _, part := range strings.Split(strings.Join(names, ","), ",") {
			total += len(part)
			if strings.HasSuffix(part, "7") {
				total++
			}
			total %= 1000003
		}
	}
	fmt.Println(total)
}
