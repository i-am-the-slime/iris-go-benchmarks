// Life map: HighLife on a wrapping world with live cells in a map of coordinates.
package main

import (
	"fmt"
	"sort"

	"holdout4/random"
)

const worldSize = 256

type cell struct{ x, y int }

func step(alive map[cell]bool) map[cell]bool {
	counts := make(map[cell]int, len(alive)*3)
	for c := range alive {
		for dx := -1; dx <= 1; dx++ {
			for dy := -1; dy <= 1; dy++ {
				if dx == 0 && dy == 0 {
					continue
				}
				counts[cell{(c.x + dx + worldSize) % worldSize, (c.y + dy + worldSize) % worldSize}]++
			}
		}
	}
	next := make(map[cell]bool, len(alive))
	for c, n := range counts {
		if alive[c] {
			if n == 2 || n == 3 {
				next[c] = true
			}
		} else if n == 3 || n == 6 {
			next[c] = true
		}
	}
	return next
}

func main() {
	generations := random.Size(60)
	alive := map[cell]bool{}
	for index, roll := range random.Ints(1234, worldSize*worldSize, 100) {
		if roll < 30 {
			alive[cell{index % worldSize, index / worldSize}] = true
		}
	}
	fmt.Printf("generations: %d\n", generations)
	fmt.Printf("initial population: %d\n", len(alive))
	births, deaths := 0, 0
	for g := 1; g <= generations; g++ {
		next := step(alive)
		for c := range next {
			if !alive[c] {
				births++
			}
		}
		for c := range alive {
			if !next[c] {
				deaths++
			}
		}
		alive = next
		if g%10 == 0 {
			fmt.Printf("generation %d: %d\n", g, len(alive))
		}
	}
	fmt.Printf("births: %d\n", births)
	fmt.Printf("deaths: %d\n", deaths)
	keys := make([]int, 0, len(alive))
	for c := range alive {
		keys = append(keys, c.x*worldSize+c.y)
	}
	sort.Ints(keys)
	fmt.Printf("final checksum: %d\n", random.Checksum(keys))
}
