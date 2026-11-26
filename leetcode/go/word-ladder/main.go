// 127. Word Ladder — BFS level by level over a set of unvisited words.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

func ladderLength(begin, end string, words []string) int {
	unvisited := make(map[string]bool, len(words))
	for _, w := range words {
		unvisited[w] = true
	}
	if !unvisited[end] {
		return 0
	}
	delete(unvisited, begin)
	level := []string{begin}
	for steps := 1; len(level) > 0; steps++ {
		var next []string
		for _, word := range level {
			if word == end {
				return steps
			}
			b := []byte(word)
			for i := range b {
				original := b[i]
				for c := byte('a'); c <= 'z'; c++ {
					if c == original {
						continue
					}
					b[i] = c
					if candidate := string(b); unvisited[candidate] {
						delete(unvisited, candidate)
						next = append(next, candidate)
					}
				}
				b[i] = original
			}
		}
		level = next
	}
	return 0
}

func randomDictionary(seed int) []string {
	const wordCount = 8000
	letters := random.Ints(uint32(seed), wordCount*5, 8)
	words := make([]string, wordCount)
	b := make([]byte, 5)
	for i := range words {
		for j := range b {
			b[j] = byte('a' + letters[i*5+j])
		}
		words[i] = string(b)
	}
	return words
}

func main() {
	printLikePureScript([]int{
		ladderLength("hit", "cog", []string{"hot", "dot", "dog", "lot", "log", "cog"}),
		ladderLength("hit", "cog", []string{"hot", "dot", "dog", "lot", "log"}),
	})
	cases := random.Size(60)
	checksum := 0
	for c := 1; c <= cases; c++ {
		words := randomDictionary(c)
		checksum = random.ChecksumStep(checksum, ladderLength(words[0], words[len(words)-1], words))
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
