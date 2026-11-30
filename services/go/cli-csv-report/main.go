// Reads a sales CSV, groups the rows by region and by region and product, and prints the
// totals per region and the products that made the most revenue.
//
//	cli-csv-report --input sales.csv [--top 10] [--since 2026-01-01]
package main

import (
	"cmp"
	"encoding/csv"
	"flag"
	"fmt"
	"io"
	"maps"
	"os"
	"slices"
	"strconv"
	"strings"
)

type totals struct {
	rows, units, revenue int
}

func (t *totals) add(units, revenue int) {
	t.rows++
	t.units += units
	t.revenue += revenue
}

type group struct {
	region, product string
}

func main() {
	input := flag.String("input", "sales.csv", "the sales, - for standard input")
	top := flag.Int("top", 10, "how many products to list")
	since := flag.String("since", "", "only rows on or after this date")
	flag.Parse()

	var source io.Reader = os.Stdin
	if *input != "-" {
		file, err := os.Open(*input)
		if err != nil {
			fail(err)
		}
		defer file.Close()
		source = file
	}
	reader := csv.NewReader(source)
	reader.ReuseRecord = true
	if _, err := reader.Read(); err != nil {
		fail(err)
	}
	byRegion := map[string]*totals{}
	byProduct := map[group]*totals{}
	rows, skipped := 0, 0
	for {
		record, err := reader.Read()
		if err == io.EOF {
			break
		}
		if err != nil {
			fail(err)
		}
		rows++
		units, err1 := strconv.Atoi(record[5])
		unitCents, err2 := strconv.Atoi(record[6])
		discount, err3 := strconv.Atoi(record[7])
		if err1 != nil || err2 != nil || err3 != nil {
			skipped++
			continue
		}
		if record[0] < *since {
			continue
		}
		revenue := units * unitCents * (100 - discount) / 100
		region := record[1]
		if byRegion[region] == nil {
			byRegion[region] = &totals{}
		}
		byRegion[region].add(units, revenue)
		key := group{region, record[3]}
		if byProduct[key] == nil {
			byProduct[key] = &totals{}
		}
		byProduct[key].add(units, revenue)
	}

	revenue := 0
	for _, each := range byRegion {
		revenue += each.revenue
	}
	fmt.Printf("rows %d, skipped %d, groups %d, revenue %d\n", rows, skipped, len(byProduct), revenue)
	fmt.Println("by region")
	for _, region := range slices.Sorted(maps.Keys(byRegion)) {
		each := byRegion[region]
		fmt.Printf("  %-8s %8d %10d %14d %8s\n", region, each.rows, each.units, each.revenue, average(each))
	}
	fmt.Println("top products")
	groups := slices.Collect(maps.Keys(byProduct))
	slices.SortFunc(groups, func(a, b group) int {
		return cmp.Or(cmp.Compare(byProduct[b].revenue, byProduct[a].revenue), strings.Compare(a.region, b.region), strings.Compare(a.product, b.product))
	})
	for _, key := range groups[:min(*top, len(groups))] {
		each := byProduct[key]
		fmt.Printf("  %-8s %-12s %8d %10d %14d %8s\n", key.region, key.product, each.rows, each.units, each.revenue, average(each))
	}
}

// average is the units per row with two decimals, rounded down.
func average(t *totals) string {
	hundredths := t.units * 100 / t.rows
	return fmt.Sprintf("%d.%02d", hundredths/100, hundredths%100)
}

func fail(err error) {
	fmt.Fprintln(os.Stderr, err)
	os.Exit(1)
}
