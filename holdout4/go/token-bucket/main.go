// Token bucket: per-client buckets sized by plan plus a global per-second window.
package main

import (
	"fmt"

	"holdout4/random"
)

type tier int

const (
	free tier = iota
	pro
	enterprise
)

var tierNames = [...]string{"free", "pro", "enterprise"}
var burst = [...]int{5, 20, 100}
var tokensPerSecond = [...]int{2, 10, 50}

const globalLimitPerSecond = 900

type bucket struct{ milliTokens, updatedAt int }

func tierOf(client int) tier {
	switch client % 10 {
	case 0:
		return enterprise
	case 1, 2, 3:
		return pro
	}
	return free
}

func main() {
	requestCount := random.Size(9000000)
	buckets := map[int]*bucket{}
	var allowed, denied [3]int
	denialsByClient := map[int]int{}
	throttled := 0
	windowSecond, windowUsed := 0, 0
	at := 0
	for _, row := range random.Rows(555, requestCount, 3, 1000000) {
		at += row[0] % 3
		who := row[1]
		client := who % 3000
		if who%5 == 0 {
			client = who / 5 % 30
		}
		cost := (1 + row[2]%3) * 1000

		if second := at / 1000; second != windowSecond {
			windowSecond, windowUsed = second, 0
		}
		if windowUsed >= globalLimitPerSecond {
			throttled++
			continue
		}
		windowUsed++

		t := tierOf(client)
		b, ok := buckets[client]
		if !ok {
			b = &bucket{burst[t] * 1000, at}
			buckets[client] = b
		} else {
			b.milliTokens = min(burst[t]*1000, b.milliTokens+(at-b.updatedAt)*tokensPerSecond[t])
			b.updatedAt = at
		}
		if b.milliTokens >= cost {
			b.milliTokens -= cost
			allowed[t]++
		} else {
			denied[t]++
			denialsByClient[client]++
		}
	}
	fmt.Printf("requests: %d\n", requestCount)
	for t := free; t <= enterprise; t++ {
		fmt.Printf("%s: %d allowed, %d denied\n", tierNames[t], allowed[t], denied[t])
	}
	fmt.Printf("throttled globally: %d\n", throttled)
	fmt.Printf("clients with denials: %d\n", len(denialsByClient))
	worst, most := -1, 0
	for client, times := range denialsByClient {
		if times > most || times == most && client < worst {
			worst, most = client, times
		}
	}
	if worst < 0 {
		fmt.Println("most denied: nobody")
	} else {
		fmt.Printf("most denied: client %d (%s) %d times\n", worst, tierNames[tierOf(worst)], most)
	}
}
