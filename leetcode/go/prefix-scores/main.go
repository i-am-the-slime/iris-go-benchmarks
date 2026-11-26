// 2416. Sum of Prefix Scores of Strings — a trie counting the words through each node.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

type trieNode struct {
	passing  int
	children [26]*trieNode
}

func sumPrefixScores(words []string) []int {
	root := &trieNode{}
	for _, w := range words {
		node := root
		for i := 0; i < len(w); i++ {
			c := w[i] - 'a'
			if node.children[c] == nil {
				node.children[c] = &trieNode{}
			}
			node = node.children[c]
			node.passing++
		}
	}
	scores := make([]int, len(words))
	for i, w := range words {
		node := root
		for j := 0; j < len(w); j++ {
			node = node.children[w[j]-'a']
			scores[i] += node.passing
		}
	}
	return scores
}

func randomWords(seed int) []string {
	const wordCount = 200000
	letters := random.Ints(uint32(seed), wordCount*13, 4)
	extra := random.Ints(uint32(seed+1000), wordCount, 8)
	words := make([]string, wordCount)
	b := make([]byte, 13)
	for i := range words {
		n := 6 + extra[i]
		for j := 0; j < n; j++ {
			b[j] = byte('a' + letters[i*13+j])
		}
		words[i] = string(b[:n])
	}
	return words
}

func main() {
	printLikePureScript([][]int{sumPrefixScores([]string{"abc", "ab", "bc", "b"}), sumPrefixScores([]string{"abcd"})})
	cases := random.Size(3)
	checksum := 0
	for c := 1; c <= cases; c++ {
		for _, score := range sumPrefixScores(randomWords(c)) {
			checksum = random.ChecksumStep(checksum, score)
		}
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
