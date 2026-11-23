// 295. Find Median from Data Stream — two heaps.
package main

import (
	"container/heap"
	"fmt"

	"leetcode/random"
)

type IntHeap []int

func (h IntHeap) Len() int           { return len(h) }
func (h IntHeap) Less(i, j int) bool { return h[i] < h[j] }
func (h IntHeap) Swap(i, j int)      { h[i], h[j] = h[j], h[i] }
func (h *IntHeap) Push(x any)        { *h = append(*h, x.(int)) }
func (h *IntHeap) Pop() any {
	old := *h
	x := old[len(old)-1]
	*h = old[:len(old)-1]
	return x
}

type MedianFinder struct {
	low  *IntHeap // max-heap via negated values
	high *IntHeap
}

func Constructor() MedianFinder {
	return MedianFinder{low: &IntHeap{}, high: &IntHeap{}}
}

func (m *MedianFinder) AddNum(num int) {
	heap.Push(m.low, -num)
	heap.Push(m.high, -heap.Pop(m.low).(int))
	if m.high.Len() > m.low.Len() {
		heap.Push(m.low, -heap.Pop(m.high).(int))
	}
}

// twiceMedian keeps even-sized streams in whole numbers.
func (m *MedianFinder) twiceMedian() int {
	if m.low.Len() > m.high.Len() {
		return -2 * (*m.low)[0]
	}
	return -(*m.low)[0] + (*m.high)[0]
}

func main() {
	finder := Constructor()
	checksum := 0
	for _, n := range random.Ints(5, random.Size(1000000), 1000000) {
		finder.AddNum(n)
		checksum = random.ChecksumStep(checksum, finder.twiceMedian())
	}
	fmt.Println(checksum)
}
