// Bloom filter: user names are added to a 4 Mbit filter with five double-hashed probes, then
// members and strangers are queried and checked against the true member set.
//
// Fairness: the PureScript builds the bit array in ST and checks truth with a Data.Set; the Go
// twin uses a []uint32, math/bits.OnesCount32 for the population count and a map[string]struct{}
// as the set.
package main

import (
	"fmt"
	"math/bits"
	"strconv"

	"holdout3/random"
)

const (
	bitCount   = 4194304
	probeCount = 5
)

type bloomFilter struct{ words []uint32 }

func polynomialHash(multiplier, modulus, start int, name string) int {
	h := start
	for i := 0; i < len(name); i++ {
		h = (h*multiplier + int(name[i])) % modulus
	}
	return h
}

func probes(name string) [probeCount]int {
	first := polynomialHash(31, 16777213, 7, name)
	second := 1 + polynomialHash(37, 16777199, 11, name)%(bitCount-1)
	var out [probeCount]int
	for i := range out {
		out[i] = (first + i*second) % bitCount
	}
	return out
}

func (f *bloomFilter) add(name string) {
	for _, bit := range probes(name) {
		f.words[bit>>5] |= 1 << (bit & 31)
	}
}

func (f *bloomFilter) mightContain(name string) bool {
	for _, bit := range probes(name) {
		if f.words[bit>>5]&(1<<(bit&31)) == 0 {
			return false
		}
	}
	return true
}

func userNames(seed uint32, count int) []string {
	names := make([]string, count)
	for i, n := range random.Ints(seed, count, 4000000) {
		names[i] = "user-" + strconv.Itoa(n)
	}
	return names
}

func main() {
	memberCount := random.Size(800000)
	members := userNames(1234, memberCount)
	strangers := userNames(5678, memberCount)

	filter := &bloomFilter{words: make([]uint32, bitCount/32)}
	for _, m := range members {
		filter.add(m)
	}
	trueMembers := make(map[string]struct{}, len(members))
	for _, m := range members {
		trueMembers[m] = struct{}{}
	}

	bitsSet := 0
	for _, w := range filter.words {
		bitsSet += bits.OnesCount32(w)
	}
	found := 0
	for _, m := range members {
		if filter.mightContain(m) {
			found++
		}
	}
	positives, truePositives, falsePositives := 0, 0, 0
	for _, s := range strangers {
		maybe := filter.mightContain(s)
		_, member := trueMembers[s]
		if maybe {
			positives++
			if member {
				truePositives++
			} else {
				falsePositives++
			}
		}
	}
	fmt.Printf("members: %d\n", len(trueMembers))
	fmt.Printf("bits set: %d\n", bitsSet)
	fmt.Printf("members found: %d\n", found)
	fmt.Printf("queries: %d\n", len(strangers))
	fmt.Printf("positives: %d\n", positives)
	fmt.Printf("true positives: %d\n", truePositives)
	fmt.Printf("false positives: %d\n", falsePositives)
}
