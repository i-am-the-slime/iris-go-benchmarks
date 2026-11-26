// 310. Minimum Height Trees — peel leaves layer by layer.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

func findMinHeightTrees(n int, edges [][]int) []int {
	if n <= 2 {
		out := make([]int, n)
		for i := range out {
			out[i] = i
		}
		return out
	}
	adj := make([][]int, n)
	for _, e := range edges {
		adj[e[0]] = append(adj[e[0]], e[1])
		adj[e[1]] = append(adj[e[1]], e[0])
	}
	degree := make([]int, n)
	leaves := []int{}
	for i, nb := range adj {
		degree[i] = len(nb)
		if degree[i] == 1 {
			leaves = append(leaves, i)
		}
	}
	remaining := n
	for remaining > 2 {
		remaining -= len(leaves)
		var next []int
		for _, leaf := range leaves {
			for _, nb := range adj[leaf] {
				degree[nb]--
				if degree[nb] == 1 {
					next = append(next, nb)
				}
			}
		}
		leaves = next
	}
	return leaves
}

func randomTree(seed int) [][]int {
	const n = 500000
	draws := random.Ints(uint32(seed), n-1, 1073741824)
	edges := make([][]int, n-1)
	for i := range edges {
		child := i + 1
		edges[i] = []int{child, draws[i] % child}
	}
	return edges
}

func main() {
	printLikePureScript([][]int{findMinHeightTrees(4, [][]int{{1, 0}, {1, 2}, {1, 3}}), findMinHeightTrees(6, [][]int{{3, 0}, {3, 1}, {3, 2}, {3, 4}, {5, 4}})})
	cases := random.Size(6)
	checksum := 0
	for c := 1; c <= cases; c++ {
		roots := findMinHeightTrees(500000, randomTree(c))
		sum := 0
		for _, r := range roots {
			sum += r
		}
		checksum = random.ChecksumStep(checksum, len(roots)*1000+sum)
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
