// Package random reproduces the PureScript Holdout4.Random stream bit for bit.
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
		x = Next(x)
		out[i] = int(x>>1) % bound
	}
	return out
}

// Rows returns count rows of width numbers each.
func Rows(seed uint32, count, width, bound int) [][]int {
	flat := Ints(seed, count*width, bound)
	rows := make([][]int, count)
	for i := range rows {
		rows[i] = flat[i*width : (i+1)*width]
	}
	return rows
}

// Next advances the xorshift32 state.
func Next(x uint32) uint32 {
	x ^= x << 13
	x ^= x >> 17
	x ^= x << 5
	return x
}

// Stream hands out numbers one at a time.
type Stream struct{ state uint32 }

// NewStream starts a stream at seed.
func NewStream(seed uint32) *Stream { return &Stream{seed} }

// Below returns the next number in [0, bound).
func (s *Stream) Below(bound int) int {
	s.state = Next(s.state)
	return int(s.state>>1) % bound
}

// ChecksumStep folds one more value into a running checksum.
func ChecksumStep(checksum, value int) int {
	return (checksum*31 + value%1000003) % 1000003
}

// Checksum folds all values.
func Checksum(values []int) int {
	c := 0
	for _, v := range values {
		c = ChecksumStep(c, v)
	}
	return c
}

// ChecksumString folds the bytes of an ASCII string.
func ChecksumString(s string) int {
	c := 0
	for i := 0; i < len(s); i++ {
		c = ChecksumStep(c, int(s[i]))
	}
	return c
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
