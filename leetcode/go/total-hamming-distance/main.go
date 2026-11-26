// 477. Total Hamming Distance — count the set numbers per bit.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

// differingPairsPerBit returns, for each of the 30 bits, how many pairs differ in it.
func differingPairsPerBit(nums []int) [30]int {
	var pairs [30]int
	for bit := range pairs {
		set := 0
		for _, n := range nums {
			set += n >> bit & 1
		}
		pairs[bit] = set * (len(nums) - set)
	}
	return pairs
}

func totalHammingDistance(nums []int) int {
	total := 0
	for _, p := range differingPairsPerBit(nums) {
		total += p
	}
	return total
}

func main() {
	printLikePureScript([]int{totalHammingDistance([]int{4, 14, 2}), totalHammingDistance([]int{4, 14, 4})})
	cases := random.Size(300)
	checksum := 0
	for c := 1; c <= cases; c++ {
		for _, p := range differingPairsPerBit(random.Ints(uint32(c), 46000, 1073741824)) {
			checksum = random.ChecksumStep(checksum, p)
		}
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
