// 913. Cat and Mouse — retrograde analysis from the terminal positions.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

const (
	draw      = 0
	mouseWin  = 1
	catWin    = 2
	mouseTurn = 0
	catTurn   = 1
)

func catMouseGame(graph [][]int) int {
	n := len(graph)
	result := make([][][2]int, n)
	degree := make([][][2]int, n)
	for m := range n {
		result[m] = make([][2]int, n)
		degree[m] = make([][2]int, n)
		for c := range n {
			degree[m][c][mouseTurn] = len(graph[m])
			degree[m][c][catTurn] = len(graph[c])
			for _, x := range graph[c] {
				if x == 0 {
					degree[m][c][catTurn]--
					break
				}
			}
		}
	}
	type state struct{ m, c, t int }
	queue := []state{}
	for c := 1; c < n; c++ {
		for t := range 2 {
			result[0][c][t] = mouseWin
			queue = append(queue, state{0, c, t})
			result[c][c][t] = catWin
			queue = append(queue, state{c, c, t})
		}
	}
	for len(queue) > 0 {
		cur := queue[0]
		queue = queue[1:]
		outcome := result[cur.m][cur.c][cur.t]
		var parents []state
		if cur.t == mouseTurn {
			for _, pc := range graph[cur.c] {
				if pc != 0 {
					parents = append(parents, state{cur.m, pc, catTurn})
				}
			}
		} else {
			for _, pm := range graph[cur.m] {
				parents = append(parents, state{pm, cur.c, mouseTurn})
			}
		}
		for _, p := range parents {
			if result[p.m][p.c][p.t] != draw {
				continue
			}
			if (p.t == mouseTurn && outcome == mouseWin) || (p.t == catTurn && outcome == catWin) {
				result[p.m][p.c][p.t] = outcome
				queue = append(queue, p)
			} else {
				degree[p.m][p.c][p.t]--
				if degree[p.m][p.c][p.t] == 0 {
					result[p.m][p.c][p.t] = outcome
					queue = append(queue, p)
				}
			}
		}
	}
	return result[1][2][mouseTurn]
}

func randomGraph(seed int) [][]int {
	const n = 50
	draws := random.Ints(uint32(seed), n*3, n)
	linked := make([]map[int]bool, n)
	for i := range linked {
		linked[i] = map[int]bool{}
	}
	for k, other := range draws {
		node := k / 3
		if node != other {
			linked[node][other] = true
			linked[other][node] = true
		}
	}
	graph := make([][]int, n)
	for i, set := range linked {
		for j := range set {
			graph[i] = append(graph[i], j)
		}
	}
	return graph
}

func main() {
	printLikePureScript([]int{
		catMouseGame([][]int{{2, 5}, {3}, {0, 4, 5}, {1, 4, 5}, {2, 3}, {0, 2, 3}}),
		catMouseGame([][]int{{1, 3}, {0}, {3}, {0, 2}}),
	})
	games := random.Size(3000)
	checksum := 0
	for g := 1; g <= games; g++ {
		checksum = random.ChecksumStep(checksum, catMouseGame(randomGraph(g)))
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
