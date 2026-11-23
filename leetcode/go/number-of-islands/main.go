// 200. Number of Islands — sink each island the first time we step on it.
package main

import (
	"fmt"

	"leetcode/random"
)

func numIslands(grid [][]byte) int {
	rows, cols := len(grid), len(grid[0])
	islands := 0
	type cell struct{ r, c int }
	stack := []cell{}
	for r := range rows {
		for c := range cols {
			if grid[r][c] != '1' {
				continue
			}
			islands++
			grid[r][c] = '0'
			stack = append(stack, cell{r, c})
			for len(stack) > 0 {
				cur := stack[len(stack)-1]
				stack = stack[:len(stack)-1]
				for _, d := range [4][2]int{{-1, 0}, {1, 0}, {0, -1}, {0, 1}} {
					nr, nc := cur.r+d[0], cur.c+d[1]
					if nr >= 0 && nr < rows && nc >= 0 && nc < cols && grid[nr][nc] == '1' {
						grid[nr][nc] = '0'
						stack = append(stack, cell{nr, nc})
					}
				}
			}
		}
	}
	return islands
}

func randomGrid(seed int) [][]byte {
	const size = 1500
	draws := random.Ints(uint32(seed), size*size, 100)
	grid := make([][]byte, size)
	for r := range grid {
		grid[r] = make([]byte, size)
		for c := range grid[r] {
			if draws[r*size+c] < 45 {
				grid[r][c] = '1'
			} else {
				grid[r][c] = '0'
			}
		}
	}
	return grid
}

func main() {
	cases := random.Size(10)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, numIslands(randomGrid(c)))
	}
	fmt.Println(checksum)
}
