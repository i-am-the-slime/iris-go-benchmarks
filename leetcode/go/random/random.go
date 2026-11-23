// Package random reproduces the PureScript LC.Random stream bit for bit.
package random

import (
	"os"
	"strconv"
)

// Ints returns count numbers in [0, bound) from the xorshift32 stream starting at seed.
func Ints(seed uint32, count, bound int) []int {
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

// ChecksumStep folds one more value into a running checksum.
func ChecksumStep(checksum, value int) int {
	return (checksum*31 + value%1000003) % 1000003
}

// Size reads the benchmark size from the first argument.
func Size(fallback int) int {
	if len(os.Args) < 2 {
		return fallback
	}
	n, err := strconv.Atoi(os.Args[1])
	if err != nil {
		return fallback
	}
	return n
}
