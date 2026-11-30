// Shopping cart: a shop's cart as a state machine over a stream of customer events.
package main

import (
	"errors"
	"fmt"

	"holdout4/random"
)

const productCount = 2000

type product struct{ price, stock int }

type problem int

const (
	unknownProduct problem = iota
	outOfStock
	notInCart
	emptyCart
	invalidCoupon
	problemKinds
)

var problemNames = [...]string{"unknown product", "out of stock", "not in cart", "empty cart", "invalid coupon"}

func (p problem) Error() string { return problemNames[p] }

type shop struct {
	inventory       map[int]*product
	cart            map[int]int
	discountPercent int
	revenue         int
	orders          int
	itemsSold       int
	problems        [problemKinds]int
}

func (s *shop) find(sku int) (*product, error) {
	p, ok := s.inventory[sku]
	if !ok {
		return nil, unknownProduct
	}
	return p, nil
}

func (s *shop) addToCart(sku, quantity int) error {
	p, err := s.find(sku)
	if err != nil {
		return err
	}
	if s.cart[sku]+quantity > p.stock {
		return outOfStock
	}
	s.cart[sku] += quantity
	return nil
}

func (s *shop) removeFromCart(sku, quantity int) error {
	held, ok := s.cart[sku]
	if !ok {
		return notInCart
	}
	if held <= quantity {
		delete(s.cart, sku)
	} else {
		s.cart[sku] = held - quantity
	}
	return nil
}

func (s *shop) enterCoupon(code int) error {
	if code%7 != 0 {
		return invalidCoupon
	}
	s.discountPercent = 5 + code%20
	return nil
}

func (s *shop) checkout() error {
	if len(s.cart) == 0 {
		return emptyCart
	}
	total, items := 0, 0
	for sku, quantity := range s.cart {
		p := s.inventory[sku]
		total += p.price * quantity
		items += quantity
		p.stock -= quantity
	}
	s.revenue += total - total*s.discountPercent/100
	s.orders++
	s.itemsSold += items
	s.cart = map[int]int{}
	s.discountPercent = 0
	return nil
}

func (s *shop) restock(sku, quantity int) error {
	p, err := s.find(sku)
	if err != nil {
		return err
	}
	p.stock += quantity
	return nil
}

func (s *shop) handle(kind, sku, amount int) {
	var err error
	switch {
	case kind < 9:
		err = s.addToCart(sku, 1+amount%3)
	case kind < 12:
		err = s.removeFromCart(sku, 1+amount%2)
	case kind < 13:
		err = s.enterCoupon(amount)
	case kind < 16:
		err = s.checkout()
	case kind < 17:
		err = s.restock(sku, 5+amount%30)
	case kind < 18:
		s.cart = map[int]int{}
		s.discountPercent = 0
	default:
		err = s.addToCart(sku%50, 1)
	}
	var p problem
	if errors.As(err, &p) {
		s.problems[p]++
	}
}

func main() {
	eventCount := random.Size(4500000)
	s := &shop{inventory: make(map[int]*product, productCount), cart: map[int]int{}}
	prices := random.Ints(11, productCount, 999)
	stocks := random.Ints(13, productCount, 40)
	for sku := range productCount {
		s.inventory[sku] = &product{price: prices[sku] + 1, stock: stocks[sku] + 10}
	}
	kinds := random.Ints(21, eventCount, 20)
	skus := random.Ints(22, eventCount, productCount+20)
	amounts := random.Ints(23, eventCount, 140)
	for i := range eventCount {
		s.handle(kinds[i], skus[i], amounts[i])
	}
	stockLeft := 0
	for _, p := range s.inventory {
		stockLeft += p.stock
	}
	fmt.Printf("events: %d\n", eventCount)
	fmt.Printf("orders: %d\n", s.orders)
	fmt.Printf("items sold: %d\n", s.itemsSold)
	fmt.Printf("revenue: %d\n", s.revenue)
	fmt.Printf("stock left: %d\n", stockLeft)
	for p, count := range s.problems {
		if count > 0 {
			fmt.Printf("%s: %d\n", problemNames[p], count)
		}
	}
}
