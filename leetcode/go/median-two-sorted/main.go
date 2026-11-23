// 4. Median of Two Sorted Arrays — binary search on the shorter array's cut.
package main

import (
	"fmt"
	"math"

	"leetcode/random"
)

// twiceMedian keeps even totals in whole numbers.
func twiceMedian(nums1, nums2 []int) int {
	if len(nums1) > len(nums2) {
		nums1, nums2 = nums2, nums1
	}
	m, n := len(nums1), len(nums2)
	low, high := 0, m
	for low <= high {
		i := (low + high) / 2
		j := (m+n+1)/2 - i
		aLeft, aRight := math.MinInt32, math.MaxInt32
		bLeft, bRight := math.MinInt32, math.MaxInt32
		if i > 0 {
			aLeft = nums1[i-1]
		}
		if i < m {
			aRight = nums1[i]
		}
		if j > 0 {
			bLeft = nums2[j-1]
		}
		if j < n {
			bRight = nums2[j]
		}
		switch {
		case aLeft > bRight:
			high = i - 1
		case bLeft > aRight:
			low = i + 1
		case (m+n)%2 == 1:
			return 2 * max(aLeft, bLeft)
		default:
			return max(aLeft, bLeft) + min(aRight, bRight)
		}
	}
	return 0
}

func sortedNumbers(seed uint32) []int {
	gaps := random.Ints(seed, 1000000, 1000)
	sorted := make([]int, len(gaps))
	sum := 0
	for i, g := range gaps {
		sum += g
		sorted[i] = sum
	}
	return sorted
}

func main() {
	queries := random.Size(2000000)
	first, second := sortedNumbers(31), sortedNumbers(32)
	firstStarts := random.Ints(21, queries, 900000)
	secondStarts := random.Ints(22, queries, 900000)
	checksum := 0
	for q := range queries {
		a, b := firstStarts[q], secondStarts[q]
		checksum = random.ChecksumStep(checksum, twiceMedian(first[a:a+1+a%99991], second[b:b+b%77777]))
	}
	fmt.Println(checksum)
}
