// Huffman coding of a text with English-like letter frequencies: count the letters, build the
// code tree from a priority queue, encode the text into bits, and decode the bits back.
package main

import (
	"container/heap"
	"fmt"
	"slices"
	"strings"

	"holdout2/random"
)

type node struct {
	weight, made int
	letter       byte
	zero, one    *node
}

// The queue orders trees by weight and then by when they were made, so that ties always break
// the same way.
type queue []*node

func (q queue) Len() int { return len(q) }
func (q queue) Less(i, j int) bool {
	if q[i].weight != q[j].weight {
		return q[i].weight < q[j].weight
	}
	return q[i].made < q[j].made
}
func (q queue) Swap(i, j int) { q[i], q[j] = q[j], q[i] }
func (q *queue) Push(x any)   { *q = append(*q, x.(*node)) }
func (q *queue) Pop() any {
	old := *q
	n := old[len(old)-1]
	*q = old[:len(old)-1]
	return n
}

func buildTree(counts map[byte]int) *node {
	letters := make([]byte, 0, len(counts))
	for letter := range counts {
		letters = append(letters, letter)
	}
	slices.Sort(letters)
	q := &queue{}
	for made, letter := range letters {
		*q = append(*q, &node{weight: counts[letter], made: made, letter: letter})
	}
	heap.Init(q)
	made := len(letters)
	for q.Len() > 1 {
		lightest := heap.Pop(q).(*node)
		next := heap.Pop(q).(*node)
		heap.Push(q, &node{weight: lightest.weight + next.weight, made: made, zero: lightest, one: next})
		made++
	}
	return heap.Pop(q).(*node)
}

func codeTable(n *node, path []bool, codes map[byte][]bool) {
	if n.zero == nil {
		codes[n.letter] = slices.Clone(path)
		return
	}
	codeTable(n.zero, append(path, false), codes)
	codeTable(n.one, append(path, true), codes)
}

func decode(root *node, bits []bool) string {
	var b strings.Builder
	n := root
	for _, bit := range bits {
		if bit {
			n = n.one
		} else {
			n = n.zero
		}
		if n.zero == nil {
			b.WriteByte(n.letter)
			n = root
		}
	}
	return b.String()
}

// randomText draws letters with a skew towards the front of " etaoinshrdlcumwfgypbvkjxqz".
func randomText(length int) string {
	const byFrequency = " etaoinshrdlcumwfgypbvkjxqz"
	s := random.NewStream(1952)
	text := make([]byte, length)
	for i := range text {
		spread := s.Below(27)
		text[i] = byFrequency[s.Below(spread+1)]
	}
	return string(text)
}

func main() {
	textLength := random.Size(3000000)
	text := randomText(textLength)
	counts := map[byte]int{}
	for i := 0; i < len(text); i++ {
		counts[text[i]]++
	}
	tree := buildTree(counts)
	codes := map[byte][]bool{}
	codeTable(tree, nil, codes)
	var bits []bool
	for i := 0; i < len(text); i++ {
		bits = append(bits, codes[text[i]]...)
	}

	fmt.Printf("text %d letters, %d distinct\n", textLength, len(codes))
	letters := make([]byte, 0, len(codes))
	for letter := range codes {
		letters = append(letters, letter)
	}
	slices.Sort(letters)
	for _, letter := range letters {
		var code strings.Builder
		for _, bit := range codes[letter] {
			if bit {
				code.WriteByte('1')
			} else {
				code.WriteByte('0')
			}
		}
		fmt.Printf("[%c] %s\n", letter, code.String())
	}
	checksum := 0
	for _, bit := range bits {
		value := 0
		if bit {
			value = 1
		}
		checksum = random.ChecksumStep(checksum, value)
	}
	fmt.Printf("encoded %d bits, bits checksum %d\n", len(bits), checksum)
	fmt.Printf("decoded intact %t\n", decode(tree, bits) == text)
}
