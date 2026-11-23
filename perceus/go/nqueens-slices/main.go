package main

import (
	"fmt"

	"perceus/common"
)

// safe reports whether a queen in this row is attacked by none of the queens in
// solution, the newest column first.
func safe(queen int, solution []int) bool {
	for i, q := range solution {
		diagonal := i + 1
		if queen == q || queen == q+diagonal || queen == q-diagonal {
			return false
		}
	}
	return true
}

// findSolutions returns every way to put a queen in each of the first k columns.
func findSolutions(n, k int) [][]int {
	if k <= 0 {
		return [][]int{{}}
	}
	var solutions [][]int
	for _, solution := range findSolutions(n, k-1) {
		for queen := 1; queen <= n; queen++ {
			if safe(queen, solution) {
				solutions = append(solutions, append([]int{queen}, solution...))
			}
		}
	}
	return solutions
}

func main() {
	n := common.Arg(13)
	fmt.Println(len(findSolutions(n, n)))
}
