// A sales export as CSV text, with quoted customer names that hold commas and doubled quotes,
// parsed back into orders and summed up by region and by product.
package main

import (
	"cmp"
	"encoding/csv"
	"fmt"
	"io"
	"slices"
	"strconv"
	"strings"

	"holdout2/random"
)

type order struct {
	region, product, customer string
	quantity, priceCents      int
}

func (o order) revenue() int { return o.quantity * o.priceCents }

type regionTotal struct{ orders, units, revenue int }

var (
	regions    = []string{"north", "south", "east", "west", "central", "online"}
	firstNames = []string{"Ada", "Alan", "Grace", "Edsger", "Barbara", "Donald", "Frances", "John", "Margaret", "Tony", "Leslie", "Radia"}
	lastNames  = []string{"Lovelace", "Turing", "Hopper", "Dijkstra", "Liskov", "Knuth", "Allen", "Backus", "Hamilton", "Hoare", "Lamport", "Perlman", "Ritchie", "Kay"}
)

func salesExport(rowCount int) string {
	s := random.NewStream(314)
	var b strings.Builder
	b.WriteString("region,product,customer,quantity,price_cents")
	for range rowCount {
		region := regions[s.Below(len(regions))]
		product := s.Below(40)
		first := firstNames[s.Below(len(firstNames))]
		last := lastNames[s.Below(len(lastNames))]
		var customer string
		switch s.Below(4) {
		case 0:
			customer = `"` + last + ", " + first + `"`
		case 1:
			customer = `"` + first + ` ""Ace"" ` + last + `"`
		default:
			customer = first + " " + last
		}
		quantity := s.Below(9) + 1
		price := s.Below(99) + 1
		fmt.Fprintf(&b, "\n%s,product-%d,%s,%d,%d", region, product, customer, quantity, price)
	}
	return b.String()
}

func toOrder(record []string) (order, bool) {
	if len(record) != 5 {
		return order{}, false
	}
	quantity, err := strconv.Atoi(record[3])
	if err != nil {
		return order{}, false
	}
	price, err := strconv.Atoi(record[4])
	if err != nil {
		return order{}, false
	}
	return order{record[0], record[1], record[2], quantity, price}, true
}

func main() {
	rowCount := random.Size(400000)
	reader := csv.NewReader(strings.NewReader(salesExport(rowCount)))
	var orders []order
	rows := 0
	for {
		record, err := reader.Read()
		if err == io.EOF {
			break
		}
		if err != nil {
			panic(err)
		}
		rows++
		if o, ok := toOrder(record); ok {
			orders = append(orders, o)
		}
	}

	byRegion := map[string]regionTotal{}
	productRevenue := map[string]int{}
	customers := map[string]bool{}
	var largest *order
	for i := range orders {
		o := &orders[i]
		t := byRegion[o.region]
		byRegion[o.region] = regionTotal{t.orders + 1, t.units + o.quantity, t.revenue + o.revenue()}
		productRevenue[o.product] += o.revenue()
		customers[o.customer] = true
		if largest == nil || o.revenue() > largest.revenue() {
			largest = o
		}
	}

	fmt.Printf("orders %d, rejected %d, distinct customers %d\n", len(orders), rows-len(orders), len(customers))
	regionNames := make([]string, 0, len(byRegion))
	for name := range byRegion {
		regionNames = append(regionNames, name)
	}
	slices.Sort(regionNames)
	for _, name := range regionNames {
		t := byRegion[name]
		fmt.Printf("region %s: %d orders, %d units, revenue %d\n", name, t.orders, t.units, t.revenue)
	}

	type productTotal struct {
		name    string
		revenue int
	}
	products := make([]productTotal, 0, len(productRevenue))
	for name, revenue := range productRevenue {
		products = append(products, productTotal{name, revenue})
	}
	slices.SortFunc(products, func(a, b productTotal) int {
		return cmp.Or(cmp.Compare(b.revenue, a.revenue), cmp.Compare(a.name, b.name))
	})
	for _, p := range products[:min(5, len(products))] {
		fmt.Printf("top %s revenue %d\n", p.name, p.revenue)
	}
	if largest != nil {
		fmt.Printf("largest order: %s for %s, %d\n", largest.product, largest.customer, largest.revenue())
	}
}
