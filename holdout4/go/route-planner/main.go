// Route planner: BFS hop counts over a routing table, then Kahn's algorithm over the
// loop-free upstream links and the slowest chain of hops through them.
package main

import (
	"container/heap"
	"fmt"

	"holdout4/random"
)

type link struct{ to, latency int }

type minHeap []int

func (h minHeap) Len() int           { return len(h) }
func (h minHeap) Less(i, j int) bool { return h[i] < h[j] }
func (h minHeap) Swap(i, j int)      { h[i], h[j] = h[j], h[i] }
func (h *minHeap) Push(x any)        { *h = append(*h, x.(int)) }
func (h *minHeap) Pop() any {
	old := *h
	x := old[len(old)-1]
	*h = old[:len(old)-1]
	return x
}

func hopCounts(table [][]link, start int) []int {
	hops := make([]int, len(table))
	for i := range hops {
		hops[i] = -1
	}
	hops[start] = 0
	queue := []int{start}
	for len(queue) > 0 {
		router := queue[0]
		queue = queue[1:]
		for _, l := range table[router] {
			if hops[l.to] < 0 {
				hops[l.to] = hops[router] + 1
				queue = append(queue, l.to)
			}
		}
	}
	return hops
}

func dependencyOrder(table [][]link) []int {
	incoming := make([]int, len(table))
	for _, links := range table {
		for _, l := range links {
			incoming[l.to]++
		}
	}
	ready := &minHeap{}
	for router, n := range incoming {
		if n == 0 {
			*ready = append(*ready, router)
		}
	}
	heap.Init(ready)
	order := make([]int, 0, len(table))
	for ready.Len() > 0 {
		router := heap.Pop(ready).(int)
		order = append(order, router)
		for _, l := range table[router] {
			incoming[l.to]--
			if incoming[l.to] == 0 {
				heap.Push(ready, l.to)
			}
		}
	}
	return order
}

func slowestChain(table [][]link, order []int) int {
	arrival := make([]int, len(table))
	slowest := 0
	for _, router := range order {
		slowest = max(slowest, arrival[router])
		for _, l := range table[router] {
			arrival[l.to] = max(arrival[l.to], arrival[router]+l.latency)
		}
	}
	return slowest
}

func main() {
	routerCount := random.Size(260000)
	table := make([][]link, routerCount)
	for i, row := range random.Rows(404, 3*routerCount, 2, 1000000) {
		table[i/3] = append(table[i/3], link{row[0] % routerCount, 1 + row[1]%20})
	}
	rank := func(router int) int { return router * 31 % routerCount }
	upstream := make([][]link, routerCount)
	for from, links := range table {
		for _, l := range links {
			if rank(from) < rank(l.to) {
				upstream[from] = append(upstream[from], l)
			}
		}
	}

	fromGateway := hopCounts(table, 0)
	reachable, deepest := 0, 0
	histogram := map[int]int{}
	for _, h := range fromGateway {
		if h >= 0 {
			reachable++
			deepest = max(deepest, h)
			histogram[h]++
		}
	}
	totalHops := 0
	for k := range 24 {
		for _, h := range hopCounts(table, k*7919%routerCount) {
			if h > 0 {
				totalHops += h
			}
		}
	}
	order := dependencyOrder(upstream)

	fmt.Printf("routers: %d\n", routerCount)
	fmt.Printf("links: %d\n", 3*routerCount)
	fmt.Printf("reachable from gateway 0: %d\n", reachable)
	fmt.Printf("deepest router: %d hops\n", deepest)
	for h := 0; h <= deepest; h++ {
		if count, ok := histogram[h]; ok {
			fmt.Printf("  %d hops: %d\n", h, count)
		}
	}
	fmt.Printf("total hops from 24 gateways: %d\n", totalHops)
	fmt.Printf("upstream order: %d routers, checksum %d\n", len(order), random.Checksum(order))
	fmt.Printf("slowest upstream chain: %d ms\n", slowestChain(upstream, order))
}
