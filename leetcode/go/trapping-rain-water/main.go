// 42. Trapping Rain Water — two pointers walking in from both ends.
package main

import (
	"fmt"

	"leetcode/random"
)

func trap(height []int) int {
	left, right := 0, len(height)-1
	leftMax, rightMax, water := 0, 0, 0
	for left < right {
		if height[left] < height[right] {
			leftMax = max(leftMax, height[left])
			water += leftMax - height[left]
			left++
		} else {
			rightMax = max(rightMax, height[right])
			water += rightMax - height[right]
			right--
		}
	}
	return water
}

func main() {
	cases := random.Size(200)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, trap(random.Ints(uint32(c), 100000, 10000)))
	}
	fmt.Println(checksum)
}
