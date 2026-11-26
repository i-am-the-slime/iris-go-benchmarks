// 44. Wildcard Matching — DP over pattern letters with two rows of booleans.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

func isMatch(s, p string) bool {
	prev := make([]bool, len(s)+1)
	next := make([]bool, len(s)+1)
	prev[0] = true
	for i := 0; i < len(p); i++ {
		if p[i] == '*' {
			next[0] = prev[0]
			for j := 1; j <= len(s); j++ {
				next[j] = prev[j] || next[j-1]
			}
		} else {
			next[0] = false
			for j := 1; j <= len(s); j++ {
				next[j] = prev[j-1] && (p[i] == '?' || p[i] == s[j-1])
			}
		}
		prev, next = next, prev
	}
	return prev[len(s)]
}

func randomText(seed int) string {
	draws := random.Ints(uint32(seed), 5000, 2)
	b := make([]byte, len(draws))
	for i, d := range draws {
		b[i] = 'a' + byte(d)
	}
	return string(b)
}

func patternFor(seed int, text string) string {
	draws := random.Ints(uint32(seed+1000), 5000, 1000)
	b := []byte(text)
	for i, d := range draws {
		switch {
		case d < 80:
			b[i] = '*'
		case d < 200:
			b[i] = '?'
		}
	}
	return string(b)
}

func main() {
	printLikePureScript([]bool{isMatch("aa", "a"), isMatch("aa", "*"), isMatch("cb", "?a"), isMatch("adceb", "*a*b"), isMatch("acdcb", "a*c?b")})
	cases := random.Size(24)
	checksum := 0
	for c := 1; c <= cases; c++ {
		text := randomText(c)
		matched := 0
		if isMatch(text, patternFor(c, randomText(c+500*(c%2)))) {
			matched = 1
		}
		checksum = random.ChecksumStep(checksum, matched)
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
