// 743. Network Delay Time — Dijkstra with container/heap and lazy deletion.
package main

import (
	"container/heap"
	"encoding/json"
	"fmt"
	"math"

	"leetcode/random"
)

type edge struct{ to, weight int }

type arrival struct{ time, node int }

type arrivals []arrival

func (h arrivals) Len() int           { return len(h) }
func (h arrivals) Less(i, j int) bool { return h[i].time < h[j].time }
func (h arrivals) Swap(i, j int)      { h[i], h[j] = h[j], h[i] }
func (h *arrivals) Push(x any)        { *h = append(*h, x.(arrival)) }
func (h *arrivals) Pop() any {
	old := *h
	x := old[len(old)-1]
	*h = old[:len(old)-1]
	return x
}

// networkDelayTime takes 0-based times [from, to, weight].
func networkDelayTime(times [][3]int, n, source int) int {
	adj := make([][]edge, n)
	for _, t := range times {
		adj[t[0]] = append(adj[t[0]], edge{t[1], t[2]})
	}
	dist := make([]int, n)
	for i := range dist {
		dist[i] = math.MaxInt
	}
	dist[source] = 0
	frontier := &arrivals{{0, source}}
	for frontier.Len() > 0 {
		a := heap.Pop(frontier).(arrival)
		if a.time > dist[a.node] {
			continue
		}
		for _, e := range adj[a.node] {
			if t := a.time + e.weight; t < dist[e.to] {
				dist[e.to] = t
				heap.Push(frontier, arrival{t, e.to})
			}
		}
	}
	longest := 0
	for _, d := range dist {
		if d == math.MaxInt {
			return -1
		}
		longest = max(longest, d)
	}
	return longest
}

const nodeCount = 100000

func randomNetwork(seed int) [][3]int {
	parents := random.Ints(uint32(seed), nodeCount-1, 1073741824)
	froms := random.Ints(uint32(seed+1000), 4*nodeCount, nodeCount)
	tos := random.Ints(uint32(seed+3000), 4*nodeCount, nodeCount)
	delays := random.Ints(uint32(seed+2000), 5*nodeCount-1, 100)
	times := make([][3]int, 0, len(delays))
	for i, draw := range parents {
		to := i + 1
		times = append(times, [3]int{draw % to, to, delays[i] + 1})
	}
	for i := range froms {
		times = append(times, [3]int{froms[i], tos[i], delays[nodeCount-1+i] + 1})
	}
	return times
}

func oneBased(times [][3]int) [][3]int {
	out := make([][3]int, len(times))
	for i, t := range times {
		out[i] = [3]int{t[0] - 1, t[1] - 1, t[2]}
	}
	return out
}

func main() {
	printLikePureScript([]int{
		networkDelayTime(oneBased([][3]int{{2, 1, 1}, {2, 3, 1}, {3, 4, 1}}), 4, 1),
		networkDelayTime(oneBased([][3]int{{1, 2, 1}}), 2, 0),
		networkDelayTime(oneBased([][3]int{{1, 2, 1}}), 2, 1),
	})
	cases := random.Size(4)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, networkDelayTime(randomNetwork(c), nodeCount, 0))
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
