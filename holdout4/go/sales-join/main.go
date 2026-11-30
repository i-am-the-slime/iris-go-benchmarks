// Sales join: two CSV exports joined, grouped by region and category, bad rows counted.
package main

import (
	"fmt"
	"sort"
	"strconv"
	"strings"

	"holdout4/random"
)

type customer struct {
	id                 int
	name, region, tier string
}

type order struct {
	id, customer, quantity, unitCents int
	product                           string
}

type totals struct{ revenue, orders int }

type groupKey struct{ region, category string }

var regions = []string{"north", "south", "east", "west", "central"}
var tiers = []string{"bronze", "bronze", "bronze", "silver", "silver", "gold"}
var categories = []string{"widget", "gadget", "gizmo", "doohickey", "sprocket"}

func customersCsv(count int) string {
	lines := []string{"id,name,region,tier"}
	for id, row := range random.Rows(7, count, 2, 1000000) {
		line := strconv.Itoa(id) + ",customer-" + strconv.Itoa(id) + "," + regions[row[0]%len(regions)]
		if id%997 != 0 {
			line += "," + tiers[row[1]%len(tiers)]
		}
		lines = append(lines, line)
	}
	return strings.Join(lines, "\n")
}

func ordersCsv(count int) string {
	lines := []string{"order,customer,product,quantity,unit_cents"}
	for id, row := range random.Rows(8, count, 4, 1000000) {
		quantity := "n/a"
		if row[2]%613 != 0 {
			quantity = strconv.Itoa(1 + row[2]%5)
		}
		lines = append(lines, strings.Join([]string{
			strconv.Itoa(100000 + id),
			strconv.Itoa(row[0] % 20500),
			categories[row[1]%len(categories)] + "-" + strconv.Itoa(row[1]/5%40),
			quantity,
			strconv.Itoa(1 + row[3]%400),
		}, ","))
	}
	return strings.Join(lines, "\n")
}

func parseOrder(line string) (order, bool) {
	fields := strings.Split(line, ",")
	if len(fields) != 5 {
		return order{}, false
	}
	var o order
	var err error
	if o.id, err = strconv.Atoi(fields[0]); err != nil {
		return o, false
	}
	if o.customer, err = strconv.Atoi(fields[1]); err != nil {
		return o, false
	}
	if o.quantity, err = strconv.Atoi(fields[3]); err != nil {
		return o, false
	}
	if o.unitCents, err = strconv.Atoi(fields[4]); err != nil {
		return o, false
	}
	o.product = fields[2]
	return o, true
}

func main() {
	orderCount := random.Size(700000)
	customerRows := strings.Split(customersCsv(20000), "\n")[1:]
	orderRows := strings.Split(ordersCsv(orderCount), "\n")[1:]

	customers := map[int]customer{}
	for _, line := range customerRows {
		fields := strings.Split(line, ",")
		if len(fields) != 4 {
			continue
		}
		id, err := strconv.Atoi(fields[0])
		if err != nil {
			continue
		}
		customers[id] = customer{id, fields[1], fields[2], fields[3]}
	}
	var orders []order
	for _, line := range orderRows {
		if o, ok := parseOrder(line); ok {
			orders = append(orders, o)
		}
	}

	groups := map[groupKey]*totals{}
	buyers := map[string]map[int]struct{}{}
	byTier := map[string]int{}
	orphans := 0
	for _, o := range orders {
		c, ok := customers[o.customer]
		if !ok {
			orphans++
			continue
		}
		revenue := o.quantity * o.unitCents
		category, _, _ := strings.Cut(o.product, "-")
		key := groupKey{c.region, category}
		t := groups[key]
		if t == nil {
			t = &totals{}
			groups[key] = t
		}
		t.revenue += revenue
		t.orders++
		if buyers[c.region] == nil {
			buyers[c.region] = map[int]struct{}{}
		}
		buyers[c.region][c.id] = struct{}{}
		byTier[c.tier] += revenue
	}

	fmt.Printf("customers: %d of %d rows\n", len(customers), len(customerRows))
	fmt.Printf("orders: %d of %d rows\n", len(orders), len(orderRows))
	fmt.Printf("orphaned orders: %d\n", orphans)
	regionNames := make([]string, 0, len(buyers))
	for r := range buyers {
		regionNames = append(regionNames, r)
	}
	sort.Strings(regionNames)
	sortedCategories := append([]string{}, categories...)
	sort.Strings(sortedCategories)
	for _, region := range regionNames {
		revenue := 0
		best, bestTotals := "", (*totals)(nil)
		for _, category := range sortedCategories {
			t := groups[groupKey{region, category}]
			if t == nil {
				continue
			}
			revenue += t.revenue
			if bestTotals == nil || t.revenue > bestTotals.revenue {
				best, bestTotals = category, t
			}
		}
		fmt.Printf("%s: %d buyers, revenue %d, best category %s (%d orders)\n", region, len(buyers[region]), revenue, best, bestTotals.orders)
	}
	tierNames := make([]string, 0, len(byTier))
	total := 0
	for tier, revenue := range byTier {
		tierNames = append(tierNames, tier)
		total += revenue
	}
	sort.Strings(tierNames)
	for _, tier := range tierNames {
		fmt.Printf("tier %s: %d\n", tier, byTier[tier])
	}
	fmt.Printf("gold share: %d per mille\n", byTier["gold"]/max(1, total/1000))
}
