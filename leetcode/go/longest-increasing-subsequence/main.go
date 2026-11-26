// 300. Longest Increasing Subsequence — patience sorting with binary search over the tails.
package main

import (
	"encoding/json"
	"fmt"
	"slices"

	"leetcode/random"
)

func lengthOfLIS(nums []int) int {
	var tails []int
	for _, n := range nums {
		i, _ := slices.BinarySearch(tails, n)
		if i == len(tails) {
			tails = append(tails, n)
		} else {
			tails[i] = n
		}
	}
	return len(tails)
}

func main() {
	printLikePureScript([]int{
		lengthOfLIS([]int{10, 9, 2, 5, 3, 7, 101, 18}),
		lengthOfLIS([]int{0, 1, 0, 3, 2, 3}),
		lengthOfLIS([]int{7, 7, 7, 7}),
	})
	cases := random.Size(10)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, lengthOfLIS(random.Ints(uint32(c), 2000000, 1000000000)))
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
