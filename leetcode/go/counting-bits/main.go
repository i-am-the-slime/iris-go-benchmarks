// 338. Counting Bits — a number has the bits of its half, plus its lowest bit.
package main

import (
	"fmt"

	"leetcode/random"
)

func countBits(n int) []int {
	ans := make([]int, n+1)
	for i := 1; i <= n; i++ {
		ans[i] = ans[i>>1] + i&1
	}
	return ans
}

func main() {
	cases := random.Size(20)
	checksum := 0
	for c := 1; c <= cases; c++ {
		total := 0
		for _, bits := range countBits(1000000 + c) {
			total += bits
		}
		checksum = random.ChecksumStep(checksum, total)
	}
	fmt.Println(checksum)
}
