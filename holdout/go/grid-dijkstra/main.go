// The safest way across a cave: every square of a grid has a risk from 1 to 9, and Dijkstra's
// algorithm finds the least total risk from the top left to the bottom right.
package main

import (
	"container/heap"
	"fmt"

	"holdout/random"
)

type cave struct {
	width, height int
	risks         []int
}

type entry struct{ risk, square int }

type frontier []entry

func (f frontier) Len() int { return len(f) }
func (f frontier) Less(i, j int) bool {
	if f[i].risk != f[j].risk {
		return f[i].risk < f[j].risk
	}
	return f[i].square < f[j].square
}
func (f frontier) Swap(i, j int) { f[i], f[j] = f[j], f[i] }
func (f *frontier) Push(x any)   { *f = append(*f, x.(entry)) }
func (f *frontier) Pop() any {
	old := *f
	e := old[len(old)-1]
	*f = old[:len(old)-1]
	return e
}

func lowestTotalRisk(c cave) int {
	exit := c.width*c.height - 1
	best := make([]int, c.width*c.height)
	for i := range best {
		best[i] = -1
	}
	best[0] = 0
	f := &frontier{{0, 0}}
	for f.Len() > 0 {
		e := heap.Pop(f).(entry)
		if e.risk > best[e.square] {
			continue
		}
		if e.square == exit {
			return e.risk
		}
		x, y := e.square%c.width, e.square/c.width
		try := func(neighbour int) {
			candidate := e.risk + c.risks[neighbour]
			if best[neighbour] == -1 || candidate < best[neighbour] {
				best[neighbour] = candidate
				heap.Push(f, entry{candidate, neighbour})
			}
		}
		if y > 0 {
			try(e.square - c.width)
		}
		if x > 0 {
			try(e.square - 1)
		}
		if x < c.width-1 {
			try(e.square + 1)
		}
		if y < c.height-1 {
			try(e.square + c.width)
		}
	}
	return best[exit]
}

func randomCave(seed, width, height int) cave {
	risks := random.Ints(uint32(seed), width*height, 9)
	for i := range risks {
		risks[i]++
	}
	return cave{width, height, risks}
}

func main() {
	caveCount := random.Size(40)
	total, checksum := 0, 0
	for n := 1; n <= caveCount; n++ {
		risk := lowestTotalRisk(randomCave(n, 200, 200))
		if n == 1 {
			fmt.Println("first cave", risk)
		}
		total += risk
		checksum = random.ChecksumStep(checksum, risk)
	}
	fmt.Printf("caves %d, total risk %d\n", caveCount, total)
	fmt.Println("checksum", checksum)
}
