package main

import (
	"fmt"

	"perceus/common"
)

// List is an immutable cons list; nil is the empty list.
type List struct {
	head int
	tail *List
}

type Solutions struct {
	head *List
	tail *Solutions
}

func safe(queen, diagonal int, xs *List) bool {
	for ; xs != nil; xs = xs.tail {
		q := xs.head
		if queen == q || queen == q+diagonal || queen == q-diagonal {
			return false
		}
		diagonal++
	}
	return true
}

func findSolutions(n, k int) *Solutions {
	if k <= 0 {
		return &Solutions{head: nil}
	}
	var acc *Solutions
	for s := findSolutions(n, k-1); s != nil; s = s.tail {
		for q := n; q > 0; q-- {
			if safe(q, 1, s.head) {
				acc = &Solutions{&List{q, s.head}, acc}
			}
		}
	}
	return acc
}

func main() {
	n := common.Arg(13)
	count := 0
	for s := findSolutions(n, n); s != nil; s = s.tail {
		count++
	}
	fmt.Println(count)
}
