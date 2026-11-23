// 3. Longest Substring Without Repeating Characters — sliding window with last-seen positions.
package main

import (
	"fmt"

	"leetcode/random"
)

func lengthOfLongestSubstring(s string) int {
	lastSeen := make(map[byte]int)
	start, longest := 0, 0
	for i := 0; i < len(s); i++ {
		if seen, ok := lastSeen[s[i]]; ok && seen >= start {
			start = seen + 1
		}
		longest = max(longest, i-start+1)
		lastSeen[s[i]] = i
	}
	return longest
}

func randomText(seed int) string {
	offsets := random.Ints(uint32(seed), 200000, 64)
	text := make([]byte, len(offsets))
	for i, o := range offsets {
		text[i] = byte(48 + o)
	}
	return string(text)
}

func main() {
	cases := random.Size(100)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, lengthOfLongestSubstring(randomText(c)))
	}
	fmt.Println(checksum)
}
