// Kruskal's minimum spanning forest of a random weighted graph, with a union-find that unites
// by size and halves paths. Every eighth of the edges, it notes how many components are left
// and how large the largest has grown.
package main

import (
	"cmp"
	"fmt"
	"slices"

	"holdout2/random"
)

// edge keeps its place in the input, so that edges of equal weight stay in that order.
type edge struct{ from, to, weight, place int }

type unionFind struct{ parents, sizes []int }

func newUnionFind(n int) *unionFind {
	u := &unionFind{make([]int, n), make([]int, n)}
	for i := range u.parents {
		u.parents[i] = i
		u.sizes[i] = 1
	}
	return u
}

// find returns the root of a node's component, pointing every node on the way at its
// grandparent.
func (u *unionFind) find(node int) int {
	for u.parents[node] != node {
		u.parents[node] = u.parents[u.parents[node]]
		node = u.parents[node]
	}
	return node
}

// union joins the components of two nodes, the smaller under the larger, and returns the size
// of the joined component, or 0 if they were one already.
func (u *unionFind) union(a, b int) int {
	rootA, rootB := u.find(a), u.find(b)
	if rootA == rootB {
		return 0
	}
	if u.sizes[rootA] < u.sizes[rootB] {
		rootA, rootB = rootB, rootA
	}
	u.parents[rootB] = rootA
	u.sizes[rootA] += u.sizes[rootB]
	return u.sizes[rootA]
}

type progress struct{ processed, weight, edges, components, largest int }

func main() {
	nodeCount := random.Size(300000)
	edgeCount := 3 * nodeCount
	froms := random.Ints(11, edgeCount, nodeCount)
	tos := random.Ints(12, edgeCount, nodeCount)
	weights := random.Ints(13, edgeCount, 1000)
	edges := make([]edge, edgeCount)
	for i := range edges {
		edges[i] = edge{froms[i], tos[i], weights[i], i}
	}
	slices.SortFunc(edges, func(a, b edge) int { return cmp.Or(cmp.Compare(a.weight, b.weight), cmp.Compare(a.place, b.place)) })

	u := newUnionFind(nodeCount)
	p := progress{components: nodeCount, largest: 1}
	milestoneEvery := max(1, edgeCount/8)
	var milestones []progress
	for _, e := range edges {
		p.processed++
		if size := u.union(e.from, e.to); size > 0 {
			p.weight += e.weight
			p.edges++
			p.components--
			p.largest = max(p.largest, size)
		}
		if p.processed%milestoneEvery == 0 {
			milestones = append(milestones, p)
		}
	}

	fmt.Printf("nodes %d, edges %d\n", nodeCount, edgeCount)
	fmt.Printf("forest weight %d, forest edges %d\n", p.weight, p.edges)
	for _, m := range milestones {
		fmt.Printf("after %d edges: %d components, largest %d\n", m.processed, m.components, m.largest)
	}
}
