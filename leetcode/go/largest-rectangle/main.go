// 84. Largest Rectangle in Histogram — monotonic stack.
package main

import (
	"fmt"

	"leetcode/random"
)

func largestRectangleArea(heights []int) int {
	stack := []int{}
	best := 0
	for i := 0; i <= len(heights); i++ {
		h := 0
		if i < len(heights) {
			h = heights[i]
		}
		for len(stack) > 0 && heights[stack[len(stack)-1]] >= h {
			top := stack[len(stack)-1]
			stack = stack[:len(stack)-1]
			width := i
			if len(stack) > 0 {
				width = i - stack[len(stack)-1] - 1
			}
			best = max(best, heights[top]*width)
		}
		stack = append(stack, i)
	}
	return best
}

func main() {
	cases := random.Size(100)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, largestRectangleArea(random.Ints(uint32(c), 100000, 10000)))
	}
	fmt.Println(checksum)
}
