// 49. Group Anagrams — words that sort to the same letters share a bucket.
package main

import (
	"fmt"
	"slices"

	"leetcode/random"
)

func groupAnagrams(strs []string) [][]string {
	groups := make(map[string][]string)
	for _, s := range strs {
		key := []byte(s)
		slices.Sort(key)
		groups[string(key)] = append(groups[string(key)], s)
	}
	out := make([][]string, 0, len(groups))
	for _, group := range groups {
		out = append(out, group)
	}
	return out
}

func randomWords(count int) []string {
	extra := random.Ints(7, count, 5)
	letters := random.Ints(11, count*8, 26)
	words := make([]string, count)
	for i := range words {
		word := make([]byte, 4+extra[i])
		for k := range word {
			word[k] = byte('a' + letters[i*8+k])
		}
		words[i] = string(word)
	}
	return words
}

func main() {
	groups := groupAnagrams(randomWords(random.Size(400000)))
	sizes := make([]int, len(groups))
	for i, g := range groups {
		sizes[i] = len(g)
	}
	slices.Sort(sizes)
	checksum := len(sizes)
	for _, s := range sizes {
		checksum = random.ChecksumStep(checksum, s)
	}
	fmt.Println(checksum)
}
