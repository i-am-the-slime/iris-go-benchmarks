// 239. Sliding Window Maximum — a monotonic deque of indices.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

func maxSlidingWindow(nums []int, k int) []int {
	maxima := make([]int, 0, len(nums)-k+1)
	deque := make([]int, 0, k)
	for i, v := range nums {
		if len(deque) > 0 && deque[0] <= i-k {
			deque = deque[1:]
		}
		for len(deque) > 0 && nums[deque[len(deque)-1]] <= v {
			deque = deque[:len(deque)-1]
		}
		deque = append(deque, i)
		if i >= k-1 {
			maxima = append(maxima, nums[deque[0]])
		}
	}
	return maxima
}

func main() {
	printLikePureScript([][]int{maxSlidingWindow([]int{1, 3, -1, -3, 5, 3, 6, 7}, 3), maxSlidingWindow([]int{1}, 1)})
	cases := random.Size(30)
	checksum := 0
	for c := 1; c <= cases; c++ {
		for _, m := range maxSlidingWindow(random.Ints(uint32(c), 1000000, 1000000), 100*c) {
			checksum = random.ChecksumStep(checksum, m)
		}
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
