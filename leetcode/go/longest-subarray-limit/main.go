// 1438. Longest Continuous Subarray With Absolute Diff <= Limit — two monotonic deques.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

func longestSubarray(nums []int, limit int) int {
	maxQ, minQ := []int{}, []int{}
	left, best := 0, 0
	for right, v := range nums {
		for len(maxQ) > 0 && nums[maxQ[len(maxQ)-1]] < v {
			maxQ = maxQ[:len(maxQ)-1]
		}
		maxQ = append(maxQ, right)
		for len(minQ) > 0 && nums[minQ[len(minQ)-1]] > v {
			minQ = minQ[:len(minQ)-1]
		}
		minQ = append(minQ, right)
		for nums[maxQ[0]]-nums[minQ[0]] > limit {
			left++
			if maxQ[0] < left {
				maxQ = maxQ[1:]
			}
			if minQ[0] < left {
				minQ = minQ[1:]
			}
		}
		best = max(best, right-left+1)
	}
	return best
}

func main() {
	printLikePureScript([]int{
		longestSubarray([]int{8, 2, 4, 7}, 4),
		longestSubarray([]int{10, 1, 2, 4, 7, 2}, 5),
		longestSubarray([]int{4, 2, 2, 2, 4, 4, 2, 2}, 0),
	})
	cases := random.Size(30)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, longestSubarray(randomWalk(c), 1000*c))
	}
	fmt.Println(checksum)
}

func randomWalk(seed int) []int {
	steps := random.Ints(uint32(seed), 1000000, 201)
	walk := make([]int, len(steps))
	position := 500000000
	for i, s := range steps {
		position += s - 100
		walk[i] = position
	}
	return walk
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
