// A sudoku solver over many generated puzzles: backtracking that always fills in the square with
// the fewest candidates first, and keeps going after the first solution to tell whether the
// puzzle has only one.
package main

import (
	"cmp"
	"fmt"
	"slices"

	"holdout/random"
)

// A grid holds 81 digits row by row, 0 for an empty square.
type grid [81]int

var peers [81][]int

func init() {
	for square := range 81 {
		row, column := square/9, square%9
		boxCorner := row/3*27 + column/3*3
		for i := range 9 {
			peers[square] = append(peers[square], row*9+i)
		}
		for i := range 9 {
			peers[square] = append(peers[square], i*9+column)
		}
		for i := range 9 {
			peers[square] = append(peers[square], boxCorner+i/3*9+i%3)
		}
	}
}

func (g *grid) candidates(square int) []int {
	var used [10]bool
	for _, peer := range peers[square] {
		used[g[peer]] = true
	}
	var digits []int
	for digit := 1; digit <= 9; digit++ {
		if !used[digit] {
			digits = append(digits, digit)
		}
	}
	return digits
}

type search struct {
	solutions int
	first     *grid
	guesses   int
}

// solve counts solutions up to two, remembering the first.
func (s *search) solve(g *grid) {
	if s.solutions >= 2 {
		return
	}
	bestSquare := -1
	var bestCandidates []int
	for square := range 81 {
		if g[square] != 0 {
			continue
		}
		candidates := g.candidates(square)
		if bestSquare == -1 || len(candidates) < len(bestCandidates) {
			bestSquare, bestCandidates = square, candidates
		}
	}
	if bestSquare == -1 {
		s.solutions++
		if s.first == nil {
			solved := *g
			s.first = &solved
		}
		return
	}
	for _, digit := range bestCandidates {
		if s.solutions >= 2 {
			return
		}
		s.guesses++
		g[bestSquare] = digit
		s.solve(g)
		g[bestSquare] = 0
	}
}

// randomPuzzle relabels the digits of the usual pattern and shuffles its rows and columns within
// their bands and stacks, then empties about six squares in ten.
func randomPuzzle(seed int) grid {
	s := random.NewStream(seed)
	draws := func(n int) []int {
		keys := make([]int, n)
		for i := range keys {
			keys[i] = s.Below(1000000)
		}
		return keys
	}
	digitKeys, rowKeys, columnKeys := draws(9), draws(9), draws(9)
	digits := []int{1, 2, 3, 4, 5, 6, 7, 8, 9}
	slices.SortFunc(digits, func(a, b int) int {
		return cmp.Or(cmp.Compare(digitKeys[a-1], digitKeys[b-1]), cmp.Compare(a, b))
	})
	withinThrees := func(keys []int) []int {
		lines := []int{0, 1, 2, 3, 4, 5, 6, 7, 8}
		slices.SortFunc(lines, func(a, b int) int {
			return cmp.Or(cmp.Compare(a/3, b/3), cmp.Compare(keys[a], keys[b]), cmp.Compare(a, b))
		})
		return lines
	}
	rows, columns := withinThrees(rowKeys), withinThrees(columnKeys)
	var g grid
	for square := range 81 {
		if s.Below(100) < 62 {
			continue
		}
		row, column := rows[square/9], columns[square%9]
		g[square] = digits[(row*3+row/3+column)%9]
	}
	return g
}

func main() {
	puzzleCount := random.Size(2000)
	unique, guesses, checksum := 0, 0, 0
	for n := 1; n <= puzzleCount; n++ {
		puzzle := randomPuzzle(n)
		var s search
		s.solve(&puzzle)
		if s.solutions == 1 {
			unique++
		}
		guesses += s.guesses
		if s.first != nil {
			for _, digit := range s.first {
				checksum = (checksum*10 + digit) % 1000003
			}
		}
	}
	fmt.Printf("puzzles %d, with one solution %d, guesses %d\n", puzzleCount, unique, guesses)
	fmt.Println("checksum", checksum)
}
