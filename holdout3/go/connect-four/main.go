// Connect four: two identical negamax engines with alpha-beta pruning to depth 7, centre columns
// first, scoring quiet positions by open lines of four; each game starts from a random opening.
//
// Fairness: the PureScript copies the 42-cell board array for every move it tries; the Go twin
// plays and undoes moves on one mutable board, as a Go programmer would. The search, move
// order, heuristic and node counts are the same.
package main

import (
	"fmt"

	"holdout3/random"
)

const (
	columnCount = 7
	rowCount    = 6
	cellCount   = columnCount * rowCount
	winScore    = 100000
	infinity    = 1000000
	searchDepth = 7
)

type player int8

const (
	none player = iota
	red
	yellow
)

func (p player) opponent() player {
	if p == red {
		return yellow
	}
	return red
}

var centreFirst = []int{3, 2, 4, 1, 5, 0, 6}

var linesOfFour, linesThrough = func() ([][4]int, [cellCount][][4]int) {
	var lines [][4]int
	directions := [][2]int{{0, 1}, {1, 0}, {1, 1}, {1, -1}}
	for row := range rowCount {
		for column := range columnCount {
			for _, d := range directions {
				var line [4]int
				ok := true
				for step := range 4 {
					r, c := row+step*d[0], column+step*d[1]
					if r < 0 || r >= rowCount || c < 0 || c >= columnCount {
						ok = false
						break
					}
					line[step] = r*columnCount + c
				}
				if ok {
					lines = append(lines, line)
				}
			}
		}
	}
	var through [cellCount][][4]int
	for _, line := range lines {
		for _, cell := range line {
			through[cell] = append(through[cell], line)
		}
	}
	return lines, through
}()

type board struct {
	cells    [cellCount]player
	heights  [columnCount]int
	toMove   player
	plies    int
	lastMove int
}

func newBoard() *board { return &board{toMove: red, lastMove: -1} }

func (b *board) play(column int) bool {
	if b.heights[column] == rowCount {
		return false
	}
	index := b.heights[column]*columnCount + column
	b.cells[index] = b.toMove
	b.heights[column]++
	b.toMove = b.toMove.opponent()
	b.plies++
	b.lastMove = index
	return true
}

func (b *board) undo(column, previousLastMove int) {
	b.heights[column]--
	b.cells[b.heights[column]*columnCount+column] = none
	b.toMove = b.toMove.opponent()
	b.plies--
	b.lastMove = previousLastMove
}

func (b *board) lastMoveWon() bool {
	if b.lastMove < 0 {
		return false
	}
	mover := b.toMove.opponent()
	for _, line := range linesThrough[b.lastMove] {
		if b.cells[line[0]] == mover && b.cells[line[1]] == mover && b.cells[line[2]] == mover && b.cells[line[3]] == mover {
			return true
		}
	}
	return false
}

func weight(n int) int {
	switch n {
	case 3:
		return 50
	case 2:
		return 5
	case 1:
		return 1
	}
	return 0
}

func (b *board) heuristic() int {
	total := 0
	for _, line := range linesOfFour {
		mine, theirs := 0, 0
		for _, cell := range line {
			switch b.cells[cell] {
			case b.toMove:
				mine++
			case none:
			default:
				theirs++
			}
		}
		if mine == 0 || theirs == 0 {
			total += weight(mine) - weight(theirs)
		}
	}
	return total
}

func (b *board) negamax(depth, alpha, beta int) (score, positions int) {
	if b.lastMoveWon() {
		return -(winScore + depth), 1
	}
	if b.plies == cellCount {
		return 0, 1
	}
	if depth == 0 {
		return b.heuristic(), 1
	}
	best, positions := -infinity, 1
	for _, column := range centreFirst {
		previous := b.lastMove
		if !b.play(column) {
			continue
		}
		reply, searched := b.negamax(depth-1, -beta, -alpha)
		b.undo(column, previous)
		score := -reply
		best = max(best, score)
		positions += searched
		alpha = max(alpha, score)
		if alpha >= beta {
			break
		}
	}
	return best, positions
}

func (b *board) bestMove() (column, positions int) {
	column, bestScore := -1, -infinity
	for _, c := range centreFirst {
		previous := b.lastMove
		if !b.play(c) {
			continue
		}
		reply, searched := b.negamax(searchDepth-1, -infinity, -bestScore)
		b.undo(c, previous)
		positions += searched
		if score := -reply; score > bestScore {
			column, bestScore = c, score
		}
	}
	return column, positions
}

type outcome int

const (
	redWon outcome = iota
	yellowWon
	drawn
)

func playGame(opening []int) (outcome, []int, int) {
	b := newBoard()
	for _, column := range opening {
		b.play(column)
	}
	moves := append([]int(nil), opening...)
	positions := 0
	for {
		if b.lastMoveWon() {
			if b.toMove.opponent() == red {
				return redWon, moves, positions
			}
			return yellowWon, moves, positions
		}
		if b.plies == cellCount {
			return drawn, moves, positions
		}
		column, searched := b.bestMove()
		b.play(column)
		moves = append(moves, column)
		positions += searched
	}
}

func main() {
	const openingPlies = 4
	gameCount := random.Size(6)
	openings := random.Ints(1984, gameCount*openingPlies, columnCount)
	var outcomes [3]int
	plies, positions, checksum := 0, 0, 0
	for g := range gameCount {
		result, moves, searched := playGame(openings[g*openingPlies : (g+1)*openingPlies])
		outcomes[result]++
		plies += len(moves)
		positions += searched
		for _, m := range moves {
			checksum = random.ChecksumStep(checksum, m)
		}
	}
	fmt.Printf("games: %d\n", gameCount)
	fmt.Printf("red wins: %d\n", outcomes[redWon])
	fmt.Printf("yellow wins: %d\n", outcomes[yellowWon])
	fmt.Printf("draws: %d\n", outcomes[drawn])
	fmt.Printf("plies: %d\n", plies)
	fmt.Printf("positions searched: %d\n", positions)
	fmt.Printf("checksum: %d\n", checksum)
}
