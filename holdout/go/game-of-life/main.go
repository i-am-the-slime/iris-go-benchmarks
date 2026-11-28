// Conway's Game of Life on a board that wraps around at the edges, run for many generations
// from a random soup.
package main

import (
	"fmt"

	"holdout/random"
)

type board struct {
	width, height int
	cells         []bool
}

func randomSoup(width, height int) board {
	draws := random.Ints(1, width*height, 100)
	cells := make([]bool, len(draws))
	for i, d := range draws {
		cells[i] = d < 35
	}
	return board{width, height, cells}
}

func (b board) alive(x, y int) bool {
	x = (x + b.width) % b.width
	y = (y + b.height) % b.height
	return b.cells[y*b.width+x]
}

func (b board) livingNeighbours(x, y int) int {
	n := 0
	for dy := -1; dy <= 1; dy++ {
		for dx := -1; dx <= 1; dx++ {
			if (dx != 0 || dy != 0) && b.alive(x+dx, y+dy) {
				n++
			}
		}
	}
	return n
}

func (b board) next() board {
	cells := make([]bool, len(b.cells))
	for y := 0; y < b.height; y++ {
		for x := 0; x < b.width; x++ {
			n := b.livingNeighbours(x, y)
			cells[y*b.width+x] = n == 3 || (b.cells[y*b.width+x] && n == 2)
		}
	}
	return board{b.width, b.height, cells}
}

func (b board) population() int {
	n := 0
	for _, alive := range b.cells {
		if alive {
			n++
		}
	}
	return n
}

func main() {
	generations := random.Size(300)
	b := randomSoup(256, 256)
	for range generations {
		b = b.next()
	}
	fmt.Println("final population", b.population())
	checksum := 0
	for i, alive := range b.cells {
		if alive {
			checksum = random.ChecksumStep(checksum, i)
		}
	}
	fmt.Println("checksum", checksum)
}
