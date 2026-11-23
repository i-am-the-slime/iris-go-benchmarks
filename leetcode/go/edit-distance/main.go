// 72. Edit Distance — the DP table, one row at a time.
package main

import (
	"fmt"

	"leetcode/random"
)

func minDistance(word1, word2 string) int {
	prev := make([]int, len(word2)+1)
	cur := make([]int, len(word2)+1)
	for j := range prev {
		prev[j] = j
	}
	for i := 1; i <= len(word1); i++ {
		cur[0] = i
		for j := 1; j <= len(word2); j++ {
			if word1[i-1] == word2[j-1] {
				cur[j] = prev[j-1]
			} else {
				cur[j] = 1 + min(prev[j-1], prev[j], cur[j-1])
			}
		}
		prev, cur = cur, prev
	}
	return prev[len(word2)]
}

func randomWord(seed int) string {
	offsets := random.Ints(uint32(seed), 2500, 4)
	word := make([]byte, len(offsets))
	for i, o := range offsets {
		word[i] = byte('a' + o)
	}
	return string(word)
}

func main() {
	cases := random.Size(30)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, minDistance(randomWord(c), randomWord(c+1000)))
	}
	fmt.Println(checksum)
}
