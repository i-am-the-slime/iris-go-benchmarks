// Dependency resolver: Kahn's algorithm over a generated package graph, always building the
// alphabetically first ready package, then the number of build layers, then the same on a graph
// with some cycles.
//
// Fairness: the PureScript keeps the ready packages in a Data.Set and the waiting counts in a
// Data.Map, both persistent; the Go twin uses container/heap for the ready packages and a mutable
// map[string]int for the counts.
package main

import (
	"container/heap"
	"fmt"
	"strconv"

	"holdout3/random"
)

type graph map[string][]string

type stringHeap []string

func (h stringHeap) Len() int           { return len(h) }
func (h stringHeap) Less(i, j int) bool { return h[i] < h[j] }
func (h stringHeap) Swap(i, j int)      { h[i], h[j] = h[j], h[i] }
func (h *stringHeap) Push(x any)        { *h = append(*h, x.(string)) }
func (h *stringHeap) Pop() any {
	old := *h
	x := old[len(old)-1]
	*h = old[:len(old)-1]
	return x
}

func main() {
	packageCount := random.Size(200000)
	g := generateGraph(packageCount)
	order, _ := resolve(g)
	tangledOrder, stuck := resolve(withBackwardsDependencies(g))

	dependencies := 0
	for _, deps := range g {
		dependencies += len(deps)
	}
	checksum := 0
	for _, p := range order {
		checksum = random.ChecksumStep(checksum, packageNumber(p))
	}
	fmt.Printf("packages: %d\n", len(g))
	fmt.Printf("dependencies: %d\n", dependencies)
	fmt.Printf("resolved: %d\n", len(order))
	fmt.Printf("build layers: %d\n", buildLayers(g, order))
	fmt.Printf("order checksum: %d\n", checksum)
	fmt.Printf("tangled resolved: %d\n", len(tangledOrder))
	fmt.Printf("tangled stuck: %d\n", stuck)
}

// resolve returns a build order and how many packages could never be built.
func resolve(g graph) ([]string, int) {
	dependents := make(map[string][]string, len(g))
	waitingOn := make(map[string]int, len(g))
	ready := &stringHeap{}
	for p, deps := range g {
		waitingOn[p] = len(deps)
		if len(deps) == 0 {
			*ready = append(*ready, p)
		}
		for _, d := range deps {
			dependents[d] = append(dependents[d], p)
		}
	}
	heap.Init(ready)
	order := make([]string, 0, len(g))
	for ready.Len() > 0 {
		p := heap.Pop(ready).(string)
		order = append(order, p)
		for _, d := range dependents[p] {
			waitingOn[d]--
			if waitingOn[d] == 0 {
				heap.Push(ready, d)
			}
		}
	}
	return order, len(g) - len(order)
}

func buildLayers(g graph, order []string) int {
	layers := make(map[string]int, len(order))
	deepest := 0
	for _, p := range order {
		layer := 0
		for _, d := range g[p] {
			if l, ok := layers[d]; ok {
				layer = max(layer, l)
			}
		}
		layers[p] = layer + 1
		deepest = max(deepest, layer+1)
	}
	return deepest
}

func packageName(n int) string { return "pkg-" + strconv.Itoa(n) }

func packageNumber(name string) int {
	n, _ := strconv.Atoi(name[4:])
	return n
}

func generateGraph(packageCount int) graph {
	numbers := random.Ints(31337, 5*packageCount, 1000000)
	g := make(graph, packageCount)
	for n := range packageCount {
		var deps []string
		if n > 0 {
			count := numbers[5*n] % 5
			deps = make([]string, 0, count)
			for slot := 1; slot <= count; slot++ {
				deps = append(deps, packageName(n-1-numbers[5*n+slot]%min(n, 500)))
			}
		}
		g[packageName(n)] = deps
	}
	return g
}

// withBackwardsDependencies ties every thousandth package in the last tenth to the next one.
func withBackwardsDependencies(g graph) graph {
	lastTenth := len(g) * 9 / 10
	tangled := make(graph, len(g))
	for p, deps := range g {
		n := packageNumber(p)
		partner := packageName(n - 1)
		if n%1000 == 999 {
			partner = packageName(n + 1)
		}
		_, exists := g[partner]
		if n > lastTenth && (n%1000 == 999 || n%1000 == 0) && exists {
			deps = append(deps[:len(deps):len(deps)], partner)
		}
		tangled[p] = deps
	}
	return tangled
}
