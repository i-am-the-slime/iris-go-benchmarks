// 146. LRU Cache — a map into a doubly linked list ordered by recency.
package main

import (
	"container/list"
	"encoding/json"
	"fmt"

	"leetcode/random"
)

type entry struct{ key, value int }

type LRUCache struct {
	capacity int
	order    *list.List
	byKey    map[int]*list.Element
}

func Constructor(capacity int) LRUCache {
	return LRUCache{capacity, list.New(), make(map[int]*list.Element, capacity)}
}

func (c *LRUCache) Get(key int) int {
	e, ok := c.byKey[key]
	if !ok {
		return -1
	}
	c.order.MoveToFront(e)
	return e.Value.(*entry).value
}

func (c *LRUCache) Put(key, value int) {
	if e, ok := c.byKey[key]; ok {
		e.Value.(*entry).value = value
		c.order.MoveToFront(e)
		return
	}
	if c.order.Len() == c.capacity {
		oldest := c.order.Back()
		c.order.Remove(oldest)
		delete(c.byKey, oldest.Value.(*entry).key)
	}
	c.byKey[key] = c.order.PushFront(&entry{key, value})
}

func main() {
	example := Constructor(2)
	example.Put(1, 1)
	example.Put(2, 2)
	one := example.Get(1)
	example.Put(3, 3)
	two := example.Get(2)
	example.Put(4, 4)
	printLikePureScript([]int{one, two, example.Get(1), example.Get(3), example.Get(4)})

	count := random.Size(2000000)
	kinds := random.Ints(1, count, 10)
	keys := random.Ints(2, count, 4000)
	values := random.Ints(3, count, 1000000)
	cache := Constructor(1500)
	checksum := 0
	for i := range kinds {
		if kinds[i] < 4 {
			checksum = random.ChecksumStep(checksum, cache.Get(keys[i])+1)
		} else {
			cache.Put(keys[i], values[i])
		}
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
