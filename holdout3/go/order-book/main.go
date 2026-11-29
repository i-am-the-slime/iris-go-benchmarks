// Order book: an event-sourced limit order book replaying placed orders, cancellations, market
// sweeps and pulled price levels, matching price first and then time.
//
// Fairness: the PureScript keeps price levels in a persistent Data.Map (findMin/findMax for the
// best price) and rebuilds level arrays on every fill; the Go twin keeps each side as a
// map[int][]restingOrder plus a sorted []int of prices maintained with slices.BinarySearch, and
// fills resting orders in place.
package main

import (
	"fmt"
	"slices"

	"holdout3/random"
)

type side int

const (
	buy side = iota
	sell
)

type restingOrder struct{ id, quantity int }

type location struct {
	side  side
	price int
}

// levels holds the orders waiting at each price, oldest first, and the prices in order.
type levels struct {
	orders map[int][]restingOrder
	prices []int
}

func newLevels() *levels { return &levels{orders: map[int][]restingOrder{}} }

func (l *levels) set(price int, level []restingOrder) {
	i, found := slices.BinarySearch(l.prices, price)
	if len(level) == 0 {
		delete(l.orders, price)
		if found {
			l.prices = slices.Delete(l.prices, i, i+1)
		}
		return
	}
	l.orders[price] = level
	if !found {
		l.prices = slices.Insert(l.prices, i, price)
	}
}

type book struct {
	bids, asks *levels
	locations  map[int]location
}

type ledger struct {
	book                                                             book
	trades, volume, tradeChecksum, cancelled, cancelsTooLate, pulled int
}

func (b *book) opposite(s side) *levels {
	if s == buy {
		return b.asks
	}
	return b.bids
}

func (b *book) own(s side) *levels {
	if s == buy {
		return b.bids
	}
	return b.asks
}

// match fills an incoming order against the best acceptable opposite prices; it returns what is
// left unfilled. A nil limit accepts any price.
func (l *ledger) match(s side, limit *int, quantity int) int {
	opposite := l.book.opposite(s)
	for quantity > 0 && len(opposite.prices) > 0 {
		price := opposite.prices[0]
		if s == sell {
			price = opposite.prices[len(opposite.prices)-1]
		}
		if limit != nil && ((s == buy && price > *limit) || (s == sell && price < *limit)) {
			break
		}
		level := opposite.orders[price]
		oldest := &level[0]
		traded := min(quantity, oldest.quantity)
		if oldest.quantity > traded {
			oldest.quantity -= traded
		} else {
			delete(l.book.locations, oldest.id)
			level = level[1:]
		}
		opposite.set(price, level)
		l.trades++
		l.volume += traded
		l.tradeChecksum = random.ChecksumStep(random.ChecksumStep(l.tradeChecksum, price), traded)
		quantity -= traded
	}
	return quantity
}

func (l *ledger) place(id int, s side, price, quantity int) {
	unfilled := l.match(s, &price, quantity)
	if unfilled == 0 {
		return
	}
	own := l.book.own(s)
	own.set(price, append(own.orders[price], restingOrder{id, unfilled}))
	l.book.locations[id] = location{s, price}
}

func (l *ledger) cancel(id int) {
	loc, ok := l.book.locations[id]
	if !ok {
		l.cancelsTooLate++
		return
	}
	own := l.book.own(loc.side)
	level := slices.DeleteFunc(own.orders[loc.price], func(o restingOrder) bool { return o.id == id })
	own.set(loc.price, level)
	delete(l.book.locations, id)
	l.cancelled++
}

func (l *ledger) pullLevel(s side, price int) {
	own := l.book.own(s)
	for _, o := range own.orders[price] {
		delete(l.book.locations, o.id)
		l.pulled++
	}
	own.set(price, nil)
}

func main() {
	eventCount := random.Size(3000000)
	numbers := random.Ints(9001, 4*eventCount, 1000000)
	l := &ledger{book: book{bids: newLevels(), asks: newLevels(), locations: map[int]location{}}}

	sideOf := func(choice int) side {
		if choice%2 == 0 {
			return buy
		}
		return sell
	}
	priceOf := func(s side, level int) int {
		if s == buy {
			return 985 + level
		}
		return 995 + level
	}

	for i := range eventCount {
		kind := numbers[4*i] % 100
		choice := numbers[4*i+1]
		level := numbers[4*i+2] % 30
		size := numbers[4*i+3]
		switch {
		case kind < 30:
			l.cancel(i - 1 - choice%300)
		case kind < 33:
			l.match(sideOf(choice), nil, 50+size%200)
		case kind < 35:
			l.pullLevel(sideOf(choice), priceOf(sideOf(choice), level))
		default:
			s := sideOf(choice)
			l.place(i, s, priceOf(s, level), 1+size%100)
		}
	}

	bestBid, bestAsk := 0, 0
	if n := len(l.book.bids.prices); n > 0 {
		bestBid = l.book.bids.prices[n-1]
	}
	if len(l.book.asks.prices) > 0 {
		bestAsk = l.book.asks.prices[0]
	}
	fmt.Printf("events: %d\n", eventCount)
	fmt.Printf("trades: %d\n", l.trades)
	fmt.Printf("volume: %d\n", l.volume)
	fmt.Printf("trade checksum: %d\n", l.tradeChecksum)
	fmt.Printf("cancelled: %d\n", l.cancelled)
	fmt.Printf("cancels too late: %d\n", l.cancelsTooLate)
	fmt.Printf("pulled: %d\n", l.pulled)
	fmt.Printf("resting orders: %d\n", len(l.book.locations))
	fmt.Printf("bid levels: %d\n", len(l.book.bids.prices))
	fmt.Printf("ask levels: %d\n", len(l.book.asks.prices))
	fmt.Printf("best bid: %d\n", bestBid)
	fmt.Printf("best ask: %d\n", bestAsk)
}
