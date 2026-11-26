// 323. Number of Connected Components in an Undirected Graph — union-find with path halving and union by size.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

type disjointSets struct{ parent, size []int }

func newDisjointSets(n int) *disjointSets {
	d := &disjointSets{make([]int, n), make([]int, n)}
	for i := range d.parent {
		d.parent[i], d.size[i] = i, 1
	}
	return d
}

func (d *disjointSets) find(x int) int {
	for d.parent[x] != x {
		d.parent[x] = d.parent[d.parent[x]]
		x = d.parent[x]
	}
	return x
}

func (d *disjointSets) union(a, b int) bool {
	a, b = d.find(a), d.find(b)
	if a == b {
		return false
	}
	if d.size[a] < d.size[b] {
		a, b = b, a
	}
	d.parent[b] = a
	d.size[a] += d.size[b]
	return true
}

func countComponents(n int, edges [][2]int) int {
	sets := newDisjointSets(n)
	components := n
	for _, e := range edges {
		if sets.union(e[0], e[1]) {
			components--
		}
	}
	return components
}

func randomEdges(seed int) [][2]int {
	as := random.Ints(uint32(seed), 700000, 1000000)
	bs := random.Ints(uint32(seed+1000), 700000, 1000000)
	edges := make([][2]int, len(as))
	for i := range edges {
		edges[i] = [2]int{as[i], bs[i]}
	}
	return edges
}

func main() {
	printLikePureScript([]int{
		countComponents(5, [][2]int{{0, 1}, {1, 2}, {3, 4}}),
		countComponents(5, [][2]int{{0, 1}, {1, 2}, {2, 3}, {3, 4}}),
	})
	cases := random.Size(10)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, countComponents(1000000, randomEdges(c)))
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
