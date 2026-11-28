// A bank with six tellers of three speeds, simulated event by event. Customers queue in one of
// two lines, VIPs ahead of everyone, and a regular customer who finds 25 people waiting walks
// out again.
package main

import (
	"container/heap"
	"fmt"
	"strconv"
	"strings"

	"holdout2/random"
)

const (
	tellerCount = 6
	patience    = 25
)

type customer struct {
	arrival, service int
	vip              bool
}

type eventKind int

const (
	arrival eventKind = iota
	departure
)

// event is a customer arriving or a teller finishing. Events at the same time happen in the
// order they were scheduled.
type event struct {
	time, seq int
	kind      eventKind
	who       int
}

type eventQueue []event

func (q eventQueue) Len() int { return len(q) }
func (q eventQueue) Less(i, j int) bool {
	if q[i].time != q[j].time {
		return q[i].time < q[j].time
	}
	return q[i].seq < q[j].seq
}
func (q eventQueue) Swap(i, j int) { q[i], q[j] = q[j], q[i] }
func (q *eventQueue) Push(x any)   { *q = append(*q, x.(event)) }
func (q *eventQueue) Pop() any {
	old := *q
	e := old[len(old)-1]
	*q = old[:len(old)-1]
	return e
}

type bank struct {
	customers                    []customer
	clock                        int
	events                       eventQueue
	scheduled                    int
	regularLine, vipLine         []customer
	idle                         [tellerCount]bool
	servedBy                     [tellerCount]int
	served, vipServed, walkedOut int
	totalWait, longestWait       int
	longestLine                  int
}

func (b *bank) schedule(time int, kind eventKind, who int) {
	heap.Push(&b.events, event{time, b.scheduled, kind, who})
	b.scheduled++
}

func (b *bank) scheduleArrival(number int) {
	if number < len(b.customers) {
		b.schedule(b.customers[number].arrival, arrival, number)
	}
}

func (b *bank) joinALine(c customer) {
	switch {
	case c.vip:
		b.vipLine = append(b.vipLine, c)
	case len(b.regularLine) >= patience:
		b.walkedOut++
		return
	default:
		b.regularLine = append(b.regularLine, c)
	}
	b.longestLine = max(b.longestLine, len(b.regularLine)+len(b.vipLine))
}

// assignTellers gives the next customer to the lowest numbered idle teller, for as long as both
// are there.
func (b *bank) assignTellers() {
	for {
		teller := -1
		for t, idle := range b.idle {
			if idle {
				teller = t
				break
			}
		}
		if teller < 0 {
			return
		}
		var c customer
		switch {
		case len(b.vipLine) > 0:
			c, b.vipLine = b.vipLine[0], b.vipLine[1:]
		case len(b.regularLine) > 0:
			c, b.regularLine = b.regularLine[0], b.regularLine[1:]
		default:
			return
		}
		wait := b.clock - c.arrival
		b.idle[teller] = false
		b.servedBy[teller]++
		b.served++
		if c.vip {
			b.vipServed++
		}
		b.totalWait += wait
		b.longestWait = max(b.longestWait, wait)
		b.schedule(b.clock+serviceTime(teller, c), departure, teller)
	}
}

// serviceTime: tellers 0 and 3 work at full speed, 1 and 4 take one and a half times as long,
// 2 and 5 twice.
func serviceTime(teller int, c customer) int {
	return c.service * (2 + teller%3) / 2
}

func (b *bank) simulate() {
	for b.events.Len() > 0 {
		e := heap.Pop(&b.events).(event)
		b.clock = e.time
		switch e.kind {
		case departure:
			b.idle[e.who] = true
		case arrival:
			b.scheduleArrival(e.who + 1)
			b.joinALine(b.customers[e.who])
		}
		b.assignTellers()
	}
}

// randomCustomers arrive 0 to 11 minutes apart, need 5 to 44 minutes at the counter, and one in
// ten is a VIP.
func randomCustomers(count int) []customer {
	gaps := random.Ints(1, count, 12)
	services := random.Ints(2, count, 40)
	vipRolls := random.Ints(3, count, 10)
	customers := make([]customer, count)
	time := 0
	for i := range customers {
		time += gaps[i]
		customers[i] = customer{time, services[i] + 5, vipRolls[i] == 0}
	}
	return customers
}

func main() {
	customerCount := random.Size(1500000)
	b := &bank{customers: randomCustomers(customerCount)}
	for t := range b.idle {
		b.idle[t] = true
	}
	b.scheduleArrival(0)
	b.simulate()

	servedBy := make([]string, tellerCount)
	for t, count := range b.servedBy {
		servedBy[t] = strconv.Itoa(count)
	}
	fmt.Printf("customers %d, last one left at %d\n", customerCount, b.clock)
	fmt.Printf("served %d, of them VIPs %d, walked out %d\n", b.served, b.vipServed, b.walkedOut)
	fmt.Printf("waited %d in all, longest %d, longest line %d\n", b.totalWait, b.longestWait, b.longestLine)
	fmt.Printf("served by teller %s\n", strings.Join(servedBy, " "))
}
