// Kitchen simulation: discrete events on a priority queue; cooks take VIP orders first.
package main

import (
	"container/heap"
	"fmt"

	"holdout4/random"
)

type dish int

const (
	salad dish = iota
	soup
	pasta
	steak
	dessert
)

var dishNames = [...]string{"salad", "soup", "pasta", "steak", "dessert"}
var preparationTime = [...]int{6, 10, 20, 40, 8}

type order struct {
	id        int
	dish      dish
	vip       bool
	arrivedAt int
}

type event struct {
	at, sequence int
	arrival      bool
	index, cook  int
	order        order
}

type agenda []event

func (a agenda) Len() int { return len(a) }
func (a agenda) Less(i, j int) bool {
	if a[i].at != a[j].at {
		return a[i].at < a[j].at
	}
	return a[i].sequence < a[j].sequence
}
func (a agenda) Swap(i, j int) { a[i], a[j] = a[j], a[i] }
func (a *agenda) Push(x any)   { *a = append(*a, x.(event)) }
func (a *agenda) Pop() any {
	old := *a
	e := old[len(old)-1]
	*a = old[:len(old)-1]
	return e
}

type kitchen struct {
	now, scheduled int
	agenda         agenda
	idle           []bool
	vipQueue       []order
	queue          []order

	served, totalWait, longestWait, vipServed, vipWait, longestQueue int
	dishes                                                           [5]int
}

func (k *kitchen) schedule(e event) {
	e.sequence = k.scheduled
	k.scheduled++
	heap.Push(&k.agenda, e)
}

func (k *kitchen) startCooking(cook int, o order) {
	wait := k.now - o.arrivedAt
	k.totalWait += wait
	k.longestWait = max(k.longestWait, wait)
	if o.vip {
		k.vipServed++
		k.vipWait += wait
	}
	k.schedule(event{at: k.now + preparationTime[o.dish], cook: cook, order: o})
}

func dishFrom(n int) dish {
	switch {
	case n < 3:
		return salad
	case n < 5:
		return soup
	case n < 7:
		return pasta
	case n < 8:
		return steak
	}
	return dessert
}

func main() {
	orderCount := random.Size(1600000)
	tickets := random.Rows(4242, orderCount, 3, 1000000)
	const cooks = 6
	k := &kitchen{idle: make([]bool, cooks+1)}
	for c := 1; c <= cooks; c++ {
		k.idle[c] = true
	}
	k.schedule(event{at: 0, arrival: true, index: 0})
	for len(k.agenda) > 0 {
		e := heap.Pop(&k.agenda).(event)
		k.now = e.at
		if e.arrival {
			t := tickets[e.index]
			o := order{id: e.index, dish: dishFrom(t[1] % 10), vip: t[2]%10 == 0, arrivedAt: k.now}
			if next := e.index + 1; next < len(tickets) {
				k.schedule(event{at: k.now + 1 + tickets[next][0]%4, arrival: true, index: next})
			}
			cook := 0
			for c := 1; c <= cooks; c++ {
				if k.idle[c] {
					cook = c
					break
				}
			}
			if cook > 0 {
				k.idle[cook] = false
				k.startCooking(cook, o)
			} else {
				if o.vip {
					k.vipQueue = append(k.vipQueue, o)
				} else {
					k.queue = append(k.queue, o)
				}
				k.longestQueue = max(k.longestQueue, len(k.vipQueue)+len(k.queue))
			}
			continue
		}
		k.served++
		k.dishes[e.order.dish]++
		switch {
		case len(k.vipQueue) > 0:
			next := k.vipQueue[0]
			k.vipQueue = k.vipQueue[1:]
			k.startCooking(e.cook, next)
		case len(k.queue) > 0:
			next := k.queue[0]
			k.queue = k.queue[1:]
			k.startCooking(e.cook, next)
		default:
			k.idle[e.cook] = true
		}
	}
	fmt.Printf("orders: %d\n", orderCount)
	fmt.Printf("served: %d\n", k.served)
	fmt.Printf("average wait: %d\n", k.totalWait/max(1, k.served))
	fmt.Printf("longest wait: %d\n", k.longestWait)
	fmt.Printf("average VIP wait: %d\n", k.vipWait/max(1, k.vipServed))
	fmt.Printf("longest queue: %d\n", k.longestQueue)
	for d, count := range k.dishes {
		if count > 0 {
			fmt.Printf("%s: %d\n", dishNames[d], count)
		}
	}
	fmt.Printf("kitchen closed at: %d\n", k.now)
}
