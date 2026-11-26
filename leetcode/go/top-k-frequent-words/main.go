// 692. Top K Frequent Words — count with a map, sort the distinct words by count then alphabetically.
package main

import (
	"cmp"
	"encoding/json"
	"fmt"
	"slices"

	"leetcode/random"
)

func topKFrequent(words []string, k int) []string {
	counts := make(map[string]int)
	for _, w := range words {
		counts[w]++
	}
	type tally struct {
		word  string
		count int
	}
	tallies := make([]tally, 0, len(counts))
	for w, n := range counts {
		tallies = append(tallies, tally{w, n})
	}
	slices.SortFunc(tallies, func(a, b tally) int {
		if c := cmp.Compare(b.count, a.count); c != 0 {
			return c
		}
		return cmp.Compare(a.word, b.word)
	})
	top := make([]string, min(k, len(tallies)))
	for i := range top {
		top[i] = tallies[i].word
	}
	return top
}

func randomWords(seed int) []string {
	as := random.Ints(uint32(seed), 1000000, 2000)
	bs := random.Ints(uint32(seed+1000), 1000000, 2000)
	words := make([]string, len(as))
	for i := range words {
		n := as[i] * bs[i] / 2000
		words[i] = string([]byte{byte('a' + n/676), byte('a' + n/26%26), byte('a' + n%26)})
	}
	return words
}

func main() {
	printLikePureScript([][]string{
		topKFrequent([]string{"i", "love", "leetcode", "i", "love", "coding"}, 2),
		topKFrequent([]string{"the", "day", "is", "sunny", "the", "the", "the", "sunny", "is", "is"}, 4),
	})
	cases := random.Size(10)
	checksum := 0
	for c := 1; c <= cases; c++ {
		for _, w := range topKFrequent(randomWords(c), 1000) {
			code := 0
			for i := 0; i < len(w); i++ {
				code = code*31 + int(w[i])
			}
			checksum = random.ChecksumStep(checksum, code)
		}
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
