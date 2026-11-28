// The cheapest order to multiply a chain of matrices of random sizes, by dynamic programming
// over ever longer runs of the chain, and the parenthesisation that achieves it.
package main

import (
	"fmt"
	"strconv"
	"strings"

	"holdout2/random"
)

type solution struct {
	cost  int
	order string
}

func solve(dims []int) solution {
	n := len(dims) - 1
	cost := make([][]int, n)
	split := make([][]int, n)
	for i := range cost {
		cost[i] = make([]int, n)
		split[i] = make([]int, n)
	}
	for length := 2; length <= n; length++ {
		for first := 0; first+length-1 < n; first++ {
			last := first + length - 1
			best, bestSplit := -1, first
			for k := first; k < last; k++ {
				c := cost[first][k] + cost[k+1][last] + dims[first]*dims[k+1]*dims[last+1]
				if best < 0 || c <= best {
					best, bestSplit = c, k
				}
			}
			cost[first][last] = best
			split[first][last] = bestSplit
		}
	}
	var b strings.Builder
	var parenthesise func(first, last int)
	parenthesise = func(first, last int) {
		if first == last {
			b.WriteString("M" + strconv.Itoa(first))
			return
		}
		k := split[first][last]
		b.WriteByte('(')
		parenthesise(first, k)
		b.WriteByte(' ')
		parenthesise(k+1, last)
		b.WriteByte(')')
	}
	parenthesise(0, n-1)
	return solution{cost[0][n-1], b.String()}
}

func nesting(order string) int {
	depth, deepest := 0, 0
	for _, c := range order {
		switch c {
		case '(':
			depth++
			deepest = max(deepest, depth)
		case ')':
			depth--
		}
	}
	return deepest
}

func dimensionsFor(count int) []int {
	dims := random.Ints(5, count+1, 60)
	for i := range dims {
		dims[i] += 5
	}
	return dims
}

func main() {
	matrixCount := random.Size(900)
	small := solve(dimensionsFor(12))
	large := solve(dimensionsFor(matrixCount))
	checksum := 0
	for i := 0; i < len(large.order); i++ {
		checksum = random.ChecksumStep(checksum, int(large.order[i]))
	}
	fmt.Printf("12 matrices: cost %d, %s\n", small.cost, small.order)
	fmt.Printf("%d matrices: cost %d, nesting %d, order checksum %d\n", matrixCount, large.cost, nesting(large.order), checksum)
}
