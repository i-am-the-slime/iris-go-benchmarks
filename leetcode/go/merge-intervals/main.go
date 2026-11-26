// 56. Merge Intervals — sort by start and extend the last merged interval in place.
package main

import (
	"cmp"
	"encoding/json"
	"fmt"
	"slices"

	"leetcode/random"
)

type interval struct{ start, end int }

func merge(intervals []interval) []interval {
	slices.SortFunc(intervals, func(a, b interval) int { return cmp.Compare(a.start, b.start) })
	merged := make([]interval, 0, len(intervals))
	for _, iv := range intervals {
		if n := len(merged); n > 0 && iv.start <= merged[n-1].end {
			merged[n-1].end = max(merged[n-1].end, iv.end)
		} else {
			merged = append(merged, iv)
		}
	}
	return merged
}

func randomIntervals(seed int) []interval {
	starts := random.Ints(uint32(seed), 1000000, 100000000)
	lengths := random.Ints(uint32(seed+1000), 1000000, 200)
	intervals := make([]interval, len(starts))
	for i := range intervals {
		intervals[i] = interval{starts[i], starts[i] + lengths[i]}
	}
	return intervals
}

func main() {
	shown := func(ivs []interval) [][2]int {
		out := make([][2]int, len(ivs))
		for i, iv := range ivs {
			out[i] = [2]int{iv.start, iv.end}
		}
		return out
	}
	printLikePureScript([][][2]int{
		shown(merge([]interval{{1, 3}, {2, 6}, {8, 10}, {15, 18}})),
		shown(merge([]interval{{1, 4}, {4, 5}})),
	})
	cases := random.Size(10)
	checksum := 0
	for c := 1; c <= cases; c++ {
		merged := merge(randomIntervals(c))
		total := 0
		for _, iv := range merged {
			total = (total + iv.end - iv.start) % 1000003
		}
		checksum = random.ChecksumStep(checksum, len(merged)+total)
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
