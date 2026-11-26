// 322. Coin Change — bottom-up DP over the amounts.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

func coinChange(coins []int, amount int) int {
	fewest := make([]int, amount+1)
	for a := 1; a <= amount; a++ {
		best := amount + 1
		for _, c := range coins {
			if c <= a {
				best = min(best, fewest[a-c]+1)
			}
		}
		fewest[a] = best
	}
	if fewest[amount] > amount {
		return -1
	}
	return fewest[amount]
}

func main() {
	printLikePureScript([]int{coinChange([]int{1, 2, 5}, 11), coinChange([]int{2}, 3), coinChange([]int{1}, 0)})
	cases := random.Size(200)
	checksum := 0
	for c := 1; c <= cases; c++ {
		coins := random.Ints(uint32(c), 6, 480)
		for i := range coins {
			coins[i] += 20
		}
		checksum = random.ChecksumStep(checksum, coinChange(coins, 300000))
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
