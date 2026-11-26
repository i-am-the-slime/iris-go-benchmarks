// 1638. Count Substrings That Differ by One Character — walk every diagonal.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

func countSubstrings(s string, t string) int {
	total := 0
	walk := func(i, j int) {
		same, before := 0, 0
		for ; i < len(s) && j < len(t); i, j = i+1, j+1 {
			if s[i] == t[j] {
				same++
			} else {
				before = same + 1
				same = 0
			}
			total += before
		}
	}
	for i := range len(s) {
		walk(i, 0)
	}
	for j := 1; j < len(t); j++ {
		walk(0, j)
	}
	return total
}

func randomWord(seed int) string {
	offsets := random.Ints(uint32(seed), 2000, 3)
	word := make([]byte, len(offsets))
	for i, o := range offsets {
		word[i] = byte('a' + o)
	}
	return string(word)
}

func main() {
	printLikePureScript([]int{countSubstrings("aba", "baba"), countSubstrings("ab", "bb")})
	cases := random.Size(20)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, countSubstrings(randomWord(c), randomWord(c+1000)))
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
