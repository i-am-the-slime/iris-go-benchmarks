// Package random reproduces the PureScript Holdout2.Random stream bit for bit.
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
		x = next(x)
		out[i] = int(x>>1) % bound
	}
	return out
}

// Stream hands out numbers one at a time, for generators that draw as they go.
type Stream struct{ state uint32 }

// NewStream starts a stream at seed.
func NewStream(seed int) *Stream { return &Stream{uint32(seed)} }

// Below returns the next number in [0, bound).
func (s *Stream) Below(bound int) int {
	s.state = next(s.state)
	return int(s.state>>1) % bound
}

func next(x uint32) uint32 {
	x ^= x << 13
	x ^= x >> 17
	x ^= x << 5
	return x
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
