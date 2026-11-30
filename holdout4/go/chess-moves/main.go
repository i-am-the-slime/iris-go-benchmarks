// Chess moves: pseudo-legal move generation over random positions, with replies and checks.
package main

import (
	"fmt"

	"holdout4/random"
)

type color int8

const (
	white color = iota
	black
)

type kind int8

const (
	none kind = iota
	king
	queen
	rook
	bishop
	knight
	pawn
)

var kindNames = [...]string{"", "king", "queen", "rook", "bishop", "knight", "pawn"}

type piece struct {
	kind  kind
	color color
}

type board [64]piece

type move struct {
	from, to int8
	captured kind
}

var straight = [][2]int{{1, 0}, {-1, 0}, {0, 1}, {0, -1}}
var diagonal = [][2]int{{1, 1}, {1, -1}, {-1, 1}, {-1, -1}}
var allDirections = append(append([][2]int{}, straight...), diagonal...)
var knightJumps = [][2]int{{1, 2}, {2, 1}, {2, -1}, {1, -2}, {-1, -2}, {-2, -1}, {-2, 1}, {-1, 2}}

func onBoard(file, rank int) bool { return file >= 0 && file < 8 && rank >= 0 && rank < 8 }

func movesFor(c color, b *board, out []move) []move {
	out = out[:0]
	for sq := range 64 {
		p := b[sq]
		if p.kind == none || p.color != c {
			continue
		}
		file, rank := sq%8, sq/8
		steps := func(offsets [][2]int) {
			for _, o := range offsets {
				f, r := file+o[0], rank+o[1]
				if !onBoard(f, r) {
					continue
				}
				target := b[r*8+f]
				if target.kind == none || target.color != c {
					out = append(out, move{int8(sq), int8(r*8 + f), target.kind})
				}
			}
		}
		slides := func(directions [][2]int) {
			for _, d := range directions {
				for f, r := file+d[0], rank+d[1]; onBoard(f, r); f, r = f+d[0], r+d[1] {
					target := b[r*8+f]
					if target.kind == none {
						out = append(out, move{int8(sq), int8(r*8 + f), none})
						continue
					}
					if target.color != c {
						out = append(out, move{int8(sq), int8(r*8 + f), target.kind})
					}
					break
				}
			}
		}
		switch p.kind {
		case king:
			steps(allDirections)
		case knight:
			steps(knightJumps)
		case rook:
			slides(straight)
		case bishop:
			slides(diagonal)
		case queen:
			slides(allDirections)
		case pawn:
			forward, startRank := 1, 1
			if c == black {
				forward, startRank = -1, 6
			}
			if r := rank + forward; onBoard(file, r) && b[r*8+file].kind == none {
				out = append(out, move{int8(sq), int8(r*8 + file), none})
				if r2 := rank + 2*forward; rank == startRank && b[r2*8+file].kind == none {
					out = append(out, move{int8(sq), int8(r2*8 + file), none})
				}
			}
			for _, df := range []int{-1, 1} {
				f, r := file+df, rank+forward
				if !onBoard(f, r) {
					continue
				}
				if target := b[r*8+f]; target.kind != none && target.color != c {
					out = append(out, move{int8(sq), int8(r*8 + f), target.kind})
				}
			}
		}
	}
	return out
}

func position(row []int) board {
	var b board
	whiteKing := row[0] % 64
	blackKing := row[1] % 64
	if blackKing == whiteKing {
		blackKing = (row[1] + 1) % 64
	}
	b[whiteKing] = piece{king, white}
	b[blackKing] = piece{king, black}
	for i := 2; i+1 < len(row); i += 2 {
		sq, what := row[i]%64, row[i+1]
		c := white
		if what/10%2 != 0 {
			c = black
		}
		var k kind
		switch code := what % 10; {
		case code == 0:
			k = queen
		case code < 3:
			k = rook
		case code < 5:
			k = bishop
		case code < 7:
			k = knight
		default:
			k = pawn
		}
		rank := sq / 8
		if b[sq].kind != none || k == pawn && (rank == 0 || rank == 7) {
			continue
		}
		b[sq] = piece{k, c}
	}
	return b
}

func main() {
	positionCount := random.Size(16000)
	var moves, replies, checks int
	var captures [7]int
	var whiteMoves, buffer []move
	for _, row := range random.Rows(64, positionCount, 30, 1000000) {
		b := position(row)
		whiteMoves = movesFor(white, &b, whiteMoves)
		for _, m := range whiteMoves {
			after := b
			after[m.to] = after[m.from]
			after[m.from] = piece{}
			moves++
			buffer = movesFor(black, &after, buffer)
			replies += len(buffer)
			buffer = movesFor(white, &after, buffer)
			for _, reply := range buffer {
				if reply.captured == king {
					checks++
					break
				}
			}
			captures[m.captured]++
		}
	}
	fmt.Printf("positions: %d\n", positionCount)
	fmt.Printf("white moves: %d\n", moves)
	fmt.Printf("black replies: %d\n", replies)
	fmt.Printf("checking moves: %d\n", checks)
	for k := king; k <= pawn; k++ {
		if captures[k] > 0 {
			fmt.Printf("captures %s: %d\n", kindNames[k], captures[k])
		}
	}
}
