// TTL cache: a read-through LRU cache whose entries also expire after a time to live.
package main

import (
	"container/list"
	"fmt"

	"holdout4/random"
)

const (
	capacity   = 4096
	timeToLive = 20000
)

type entry struct {
	key, value, expiresAt int
}

type cache struct {
	entries                                                           map[int]*list.Element
	lru                                                               *list.List
	hits, misses, expired, evicted, writes, invalidated, readChecksum int
}

func newCache() *cache {
	return &cache{entries: make(map[int]*list.Element, capacity), lru: list.New()}
}

func (c *cache) forget(key int, el *list.Element) {
	c.lru.Remove(el)
	delete(c.entries, key)
}

func (c *cache) store(now, key, value int) {
	if el, ok := c.entries[key]; ok {
		c.forget(key, el)
	} else if len(c.entries) >= capacity {
		oldest := c.lru.Back()
		c.forget(oldest.Value.(*entry).key, oldest)
		c.evicted++
	}
	c.entries[key] = c.lru.PushFront(&entry{key, value, now + timeToLive})
}

func (c *cache) read(now, key int) {
	if el, ok := c.entries[key]; ok {
		e := el.Value.(*entry)
		if e.expiresAt > now {
			c.hits++
			c.readChecksum = random.ChecksumStep(c.readChecksum, e.value)
			c.lru.MoveToFront(el)
			return
		}
		c.expired++
		c.forget(key, el)
	}
	value := slowStore(key, now)
	c.misses++
	c.store(now, key, value)
	c.readChecksum = random.ChecksumStep(c.readChecksum, value)
}

func slowStore(key, now int) int { return (key*31 + now/1000) % 10007 }

func main() {
	requestCount := random.Size(4500000)
	c := newCache()
	for now, row := range random.Rows(99, requestCount, 3, 1000000) {
		kind, which, value := row[0]%100, row[1], row[2]
		key := which % 3000
		if which%4 == 0 {
			key = which % 50000
		}
		switch {
		case kind < 85:
			c.read(now, key)
		case kind < 97:
			c.writes++
			c.store(now, key, value%10007)
		default:
			if el, ok := c.entries[key]; ok {
				c.invalidated++
				c.forget(key, el)
			}
		}
	}
	fmt.Printf("requests: %d\n", requestCount)
	fmt.Printf("hits: %d\n", c.hits)
	fmt.Printf("misses: %d\n", c.misses)
	fmt.Printf("expired: %d\n", c.expired)
	fmt.Printf("evicted: %d\n", c.evicted)
	fmt.Printf("writes: %d\n", c.writes)
	fmt.Printf("invalidated: %d\n", c.invalidated)
	fmt.Printf("cached at the end: %d\n", len(c.entries))
	fmt.Printf("read checksum: %d\n", c.readChecksum)
}
