// Pricing rules: each product kind knows its unit price, tax rate and volume discount; carts are
// quoted line by line into receipts that add up, then a cart coupon applies on top.
//
// Fairness: the PureScript uses a type class with one instance per product kind, a sum type of
// line items and Monoid receipts combined with foldMap; the Go twin uses an interface, a slice
// of lines holding interface values, and a receipt struct with an add method.
package main

import (
	"fmt"

	"holdout3/random"
)

// portion takes a rate in basis points of an amount in cents, rounded.
func portion(basisPoints, cents int) int { return (cents*basisPoints + 5000) / 10000 }

type priced interface {
	unitPrice() int
	taxRate() int
	volumeDiscount(quantity, subtotal int) int
}

type book struct{ listPrice int }
type gadget struct{ listPrice, warrantyYears int }
type grocery struct{ pricePerKilo, grams int }
type subscription struct{ monthly, months int }

func (b book) unitPrice() int { return b.listPrice }
func (b book) taxRate() int   { return 700 }
func (b book) volumeDiscount(quantity, subtotal int) int {
	if quantity >= 3 {
		return portion(1000, subtotal)
	}
	return 0
}

func (g gadget) unitPrice() int { return g.listPrice + g.warrantyYears*1500 }
func (g gadget) taxRate() int   { return 1900 }
func (g gadget) volumeDiscount(quantity, subtotal int) int {
	if quantity >= 3 {
		return portion(500, subtotal)
	}
	return 0
}

func (g grocery) unitPrice() int                     { return (g.pricePerKilo*g.grams + 500) / 1000 }
func (g grocery) taxRate() int                       { return 700 }
func (g grocery) volumeDiscount(quantity, _ int) int { return quantity / 3 * g.unitPrice() }

func (s subscription) unitPrice() int { return s.months * s.monthly }
func (s subscription) taxRate() int   { return 1900 }
func (s subscription) volumeDiscount(quantity, _ int) int {
	if s.months >= 12 {
		return quantity * s.monthly
	}
	return 0
}

type receipt struct {
	subtotal, discount, tax, items int
	couponApplied                  bool
}

func (r *receipt) add(o receipt) {
	r.subtotal += o.subtotal
	r.discount += o.discount
	r.tax += o.tax
	r.items += o.items
	r.couponApplied = r.couponApplied || o.couponApplied
}

func (r receipt) amountDue() int { return r.subtotal - r.discount + r.tax }

func quote(p priced, quantity int) receipt {
	subtotal := quantity * p.unitPrice()
	discount := p.volumeDiscount(quantity, subtotal)
	return receipt{subtotal: subtotal, discount: discount, tax: portion(p.taxRate(), subtotal-discount), items: quantity}
}

type lineItem struct {
	product  priced
	quantity int
}

func checkout(cart []lineItem) receipt {
	var total receipt
	for _, line := range cart {
		total.add(quote(line.product, line.quantity))
	}
	if discounted := total.subtotal - total.discount; discounted > 50000 {
		total.discount += portion(500, discounted)
		total.couponApplied = true
	}
	return total
}

func generateCarts(cartCount int) [][]lineItem {
	const perCart = 1 + 12*4
	numbers := random.Ints(1999, cartCount*perCart, 100000)
	carts := make([][]lineItem, cartCount)
	for i := range carts {
		start := i * perCart
		lines := make([]lineItem, 1+numbers[start]%12)
		for l := range lines {
			at := start + 1 + l*4
			price, detail, quantity := numbers[at+1], numbers[at+2], numbers[at+3]
			switch numbers[at] % 4 {
			case 0:
				lines[l] = lineItem{book{800 + price%5200}, 1 + quantity%5}
			case 1:
				lines[l] = lineItem{gadget{5000 + price%55000, detail % 4}, 1 + quantity%4}
			case 2:
				lines[l] = lineItem{grocery{200 + price%2800, 100 + detail%1900}, 1 + quantity%7}
			default:
				lines[l] = lineItem{subscription{500 + price%2000, 1 + detail%24}, 1 + quantity%2}
			}
		}
		carts[i] = lines
	}
	return carts
}

func main() {
	cartCount := random.Size(1000000)
	carts := generateCarts(cartCount)
	lines, items, coupons, checksum := 0, 0, 0, 0
	for _, cart := range carts {
		lines += len(cart)
		r := checkout(cart)
		items += r.items
		if r.couponApplied {
			coupons++
		}
		for _, v := range []int{r.subtotal, r.discount, r.tax, r.amountDue()} {
			checksum = random.ChecksumStep(checksum, v)
		}
	}
	fmt.Printf("carts: %d\n", cartCount)
	fmt.Printf("lines: %d\n", lines)
	fmt.Printf("items: %d\n", items)
	fmt.Printf("coupons applied: %d\n", coupons)
	fmt.Printf("checksum: %d\n", checksum)
}
