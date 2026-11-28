// An LFU cache in front of a slow store, replaying a trace of requests whose popular keys move
// halfway through. When full, the cache evicts the entry used least often, and of those the one
// used longest ago.
package main

import (
	"container/heap"
	"fmt"

	"holdout2/random"
)

type entry struct {
	key, value, uses, lastUsed int
	index                      int
}

type evictionHeap []*entry

func (h evictionHeap) Len() int { return len(h) }
func (h evictionHeap) Less(i, j int) bool {
	if h[i].uses != h[j].uses {
		return h[i].uses < h[j].uses
	}
	return h[i].lastUsed < h[j].lastUsed
}
func (h evictionHeap) Swap(i, j int) {
	h[i], h[j] = h[j], h[i]
	h[i].index = i
	h[j].index = j
}
func (h *evictionHeap) Push(x any) {
	e := x.(*entry)
	e.index = len(*h)
	*h = append(*h, e)
}
func (h *evictionHeap) Pop() any {
	old := *h
	e := old[len(old)-1]
	*h = old[:len(old)-1]
	return e
}

type cache struct {
	capacity        int
	entries         map[int]*entry
	order           evictionHeap
	clock           int
	hits, misses    int
	evictions       int
	evictedChecksum int
	servedChecksum  int
}

func newCache(capacity int) *cache {
	return &cache{capacity: capacity, entries: make(map[int]*entry, capacity)}
}

func (c *cache) request(key int) {
	if e, ok := c.entries[key]; ok {
		e.uses++
		e.lastUsed = c.clock
		heap.Fix(&c.order, e.index)
		c.hits++
		c.servedChecksum = random.ChecksumStep(c.servedChecksum, e.value)
	} else {
		if len(c.entries) >= c.capacity {
			victim := heap.Pop(&c.order).(*entry)
			delete(c.entries, victim.key)
			c.evictions++
			c.evictedChecksum = random.ChecksumStep(c.evictedChecksum, victim.key)
		}
		e := &entry{key: key, value: slowStoreValue(key), uses: 1, lastUsed: c.clock}
		heap.Push(&c.order, e)
		c.entries[key] = e
		c.misses++
		c.servedChecksum = random.ChecksumStep(c.servedChecksum, e.value)
	}
	c.clock++
}

func slowStoreValue(key int) int { return (key*7919 + 13) % 1000003 }

// requestTrace asks for small keys far more often than large ones, and in the second half every
// key moves up by 3000, so what was popular goes stale.
func requestTrace(count int) []int {
	s := random.NewStream(2024)
	trace := make([]int, count)
	for i := range trace {
		spread := s.Below(8192)
		key := s.Below(spread + 1)
		if i >= count/2 {
			key += 3000
		}
		trace[i] = key
	}
	return trace
}

func main() {
	requestCount := random.Size(600000)
	trace := requestTrace(requestCount)
	fmt.Printf("requests %d\n", requestCount)
	for _, capacity := range []int{64, 512, 4096} {
		c := newCache(capacity)
		for _, key := range trace {
			c.request(key)
		}
		fmt.Printf("capacity %d: hits %d, misses %d, evictions %d, evicted checksum %d, served checksum %d\n",
			capacity, c.hits, c.misses, c.evictions, c.evictedChecksum, c.servedChecksum)
	}
}
