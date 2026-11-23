package main

import (
	"math"
	"sort"
	"strings"
)

// randomInts reproduces Sweep.Data.randomInts: count numbers in [0, bound) from xorshift32.
func randomInts(seed uint32, count, bound int) []int {
	out := make([]int, count)
	x := seed
	for i := range out {
		x ^= x << 13
		x ^= x >> 17
		x ^= x << 5
		out[i] = int(x>>1) % bound
	}
	return out
}

func randomNumbers(seed uint32, count int) []float64 {
	ints := randomInts(seed, count, 100000)
	out := make([]float64, count)
	for i, x := range ints {
		out[i] = float64(x) / 7.0
	}
	return out
}

func randomWords(seed uint32, count int) []string {
	draws := randomInts(seed, count*9, 16)
	words := make([]string, count)
	for w := range words {
		start := w * 9
		letters := 1 + draws[start]%8
		b := make([]byte, letters)
		for offset := 1; offset <= letters; offset++ {
			b[offset-1] = byte('a' + draws[start+offset])
		}
		words[w] = string(b)
	}
	return words
}

func randomText(seed uint32, count int) string {
	return strings.Join(randomWords(seed, count), " ")
}

func euclidMod(a, b int) int {
	m := a % b
	if m < 0 {
		m += b
	}
	return m
}

func checksumStep(checksum, value int) int {
	return euclidMod(checksum*31+euclidMod(value, 1000003), 1000003)
}

func digestInts(xs []int) int {
	c := 0
	for _, x := range xs {
		c = checksumStep(c, x)
	}
	return c
}

func digestNumber(x float64) int { return int(math.Floor(x - 1000003.0*math.Floor(x/1000003.0))) }

func digestNumbers(xs []float64) int {
	c := 0
	for _, x := range xs {
		c = checksumStep(c, digestNumber(x))
	}
	return c
}

func digestString(s string) int {
	c := len([]rune(s))
	for _, r := range s {
		c = checksumStep(c, int(r))
	}
	return c
}

func digestStrings(xs []string) int {
	c := 0
	for _, x := range xs {
		c = checksumStep(c, digestString(x))
	}
	return c
}

type pair struct{ first, second int }

func digestPairs(xs []pair) int {
	c := 0
	for _, p := range xs {
		c = checksumStep(checksumStep(c, p.first), p.second)
	}
	return c
}

func digestIntMap(m map[int]int) int {
	keys := make([]int, 0, len(m))
	for k := range m {
		keys = append(keys, k)
	}
	sort.Ints(keys)
	c := 0
	for _, k := range keys {
		c = checksumStep(checksumStep(c, k), m[k])
	}
	return c
}

func digestStringMap(m map[string]int) int {
	keys := make([]string, 0, len(m))
	for k := range m {
		keys = append(keys, k)
	}
	sort.Strings(keys)
	c := 0
	for _, k := range keys {
		c = checksumStep(checksumStep(c, digestString(k)), m[k])
	}
	return c
}

func digestIntSet(m map[int]struct{}) int {
	keys := make([]int, 0, len(m))
	for k := range m {
		keys = append(keys, k)
	}
	sort.Ints(keys)
	return digestInts(keys)
}

func digestStringSet(m map[string]struct{}) int {
	keys := make([]string, 0, len(m))
	for k := range m {
		keys = append(keys, k)
	}
	sort.Strings(keys)
	return digestStrings(keys)
}

func digestBool(b bool) int {
	if b {
		return 1
	}
	return 0
}

func digestMaybeInt(found bool, value int) int {
	if found {
		return value
	}
	return -1
}
