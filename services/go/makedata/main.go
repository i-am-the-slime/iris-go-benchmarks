// Writes the CLI benchmarks' inputs, the same bytes on every run.
//
//	makedata logs   N out.log    an access log of N lines (3,300,000 make about 200 MB)
//	makedata orders N out.json   a JSON array of N orders (300,000 make about 100 MB)
//	makedata csv    N out.csv    a sales CSV of N rows (2,500,000 make about 150 MB)
//	makedata tree   N dir        a directory tree of N files (50,000 make about 200 MB)
package main

import (
	"bufio"
	"fmt"
	"os"
	"strconv"
)

// xorshift is a small generator, so the data doesn't depend on Go's math/rand.
type xorshift uint64

func (state *xorshift) next(bound int) int {
	x := uint64(*state)
	x ^= x << 13
	x ^= x >> 7
	x ^= x << 17
	*state = xorshift(x)
	return int(x % uint64(bound))
}

func main() {
	if len(os.Args) != 4 {
		fmt.Fprintln(os.Stderr, "usage: makedata logs|orders N out")
		os.Exit(2)
	}
	count, err := strconv.Atoi(os.Args[2])
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(2)
	}
	if os.Args[1] == "tree" {
		if err := writeTree(os.Args[3], count); err != nil {
			fmt.Fprintln(os.Stderr, err)
			os.Exit(1)
		}
		return
	}
	file, err := os.Create(os.Args[3])
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	out := bufio.NewWriterSize(file, 1<<20)
	random := xorshift(88172645463325252)
	switch os.Args[1] {
	case "logs":
		writeLogs(out, &random, count)
	case "orders":
		writeOrders(out, &random, count)
	case "csv":
		writeSales(out, &random, count)
	}
	out.Flush()
	file.Close()
}

var methods = []string{"GET", "GET", "GET", "GET", "POST", "PUT", "DELETE"}

func writeLogs(out *bufio.Writer, random *xorshift, count int) {
	for line := range count {
		if line%100000 == 99999 {
			out.WriteString("-- log rotated --\n")
			continue
		}
		seconds := 1795000000 + line/40
		day, rest := 30, seconds%86400
		method := methods[random.next(len(methods))]
		status := []int{200, 200, 200, 200, 200, 200, 201, 204, 301, 304, 400, 404, 404, 500, 503}[random.next(15)]
		latency := 200 + random.next(5000) + random.next(1000)*random.next(1000)/50
		fmt.Fprintf(out, "2026-11-%02dT%02d:%02d:%02dZ %s %s %d %d %d u%d\n",
			day, rest/3600, rest%3600/60, rest%60, method, randomPath(random), status, random.next(20000), latency, random.next(5000))
	}
}

func randomPath(random *xorshift) string {
	switch random.next(9) {
	case 0, 1, 2:
		return "/api/items/" + strconv.Itoa(random.next(100000))
	case 3:
		return "/api/items"
	case 4:
		return "/api/users/" + strconv.Itoa(random.next(5000)) + "/orders"
	case 5:
		return "/api/orders/" + strconv.Itoa(random.next(100000)) + "/pay"
	case 6:
		return "/api/search"
	case 7:
		return "/health"
	}
	return "/static/app." + []string{"js", "css", "svg"}[random.next(3)]
}

var statuses = []string{"paid", "paid", "paid", "pending", "cancelled", "refunded"}
var tagNames = []string{"gift", "express", "bulk", "fragile", "returning", "vip"}
var countries = []string{"DE", "FR", "NL", "US", "JP", "BR"}

func writeOrders(out *bufio.Writer, random *xorshift, count int) {
	out.WriteString("[\n")
	for number := range count {
		if number > 0 {
			out.WriteString(",\n")
		}
		fmt.Fprintf(out, `{"id":%d,"customer":{"id":"c%d","name":"Customer %d","country":"%s"},"status":"%s","createdAt":"2026-%02d-%02dT%02d:%02d:00Z","items":[`,
			number+1, random.next(50000), random.next(50000), countries[random.next(len(countries))], statuses[random.next(len(statuses))],
			random.next(12)+1, random.next(28)+1, random.next(24), random.next(60))
		for item := range random.next(6) + 1 {
			if item > 0 {
				out.WriteString(",")
			}
			fmt.Fprintf(out, `{"sku":"SKU-%d","quantity":%d,"unitCents":%d}`, random.next(10000), random.next(9)+1, random.next(20000)+50)
		}
		out.WriteString(`],"tags":[`)
		for tag := range random.next(3) {
			if tag > 0 {
				out.WriteString(",")
			}
			fmt.Fprintf(out, `"%s"`, tagNames[random.next(len(tagNames))])
		}
		fmt.Fprintf(out, `],"note":%s}`, strconv.Quote([]string{"", "leave at the door", "ring twice", "call before \"delivery\""}[random.next(4)]))
	}
	out.WriteString("\n]\n")
}

var regions = []string{"north", "south", "east", "west", "central", "coast", "alps", "islands"}
var channels = []string{"store", "web", "phone"}

func writeSales(out *bufio.Writer, random *xorshift, count int) {
	out.WriteString("date,region,store,product,channel,units,unit_cents,discount_pct\n")
	for row := range count {
		units := strconv.Itoa(random.next(40) + 1)
		if row%50000 == 49999 {
			units = "n/a"
		}
		fmt.Fprintf(out, "2026-%02d-%02d,%s,store-%02d,product-%03d,%s,%s,%d,%d\n",
			random.next(12)+1, random.next(28)+1, regions[random.next(len(regions))], random.next(50),
			random.next(200), channels[random.next(len(channels))], units, random.next(50000)+99, []int{0, 0, 0, 5, 10, 15, 25}[random.next(7)])
	}
}

var extensions = []string{".json", ".md", ".go", ".txt", ".png", ".purs"}

// writeTree spreads the files over 50 directories of 20 subdirectories each. One in ten files
// repeats the contents of one of 500 templates, so some contents are duplicated.
func writeTree(root string, count int) error {
	random := xorshift(2463534242)
	for number := range count {
		directory := fmt.Sprintf("%s/d%02d/s%02d", root, number%50, number/50%20)
		if number < 1000 {
			if err := os.MkdirAll(directory, 0o755); err != nil {
				return err
			}
		}
		size := 64 + random.next(4000)
		if random.next(20) == 0 {
			size += random.next(60000)
		}
		seed := uint64(number) + 1
		if random.next(10) == 0 {
			seed = uint64(random.next(500)) + 1_000_000
			size = 1024 + int(seed%5000)*7
		}
		content := make([]byte, size)
		filler := xorshift(seed*2654435761 + 1)
		for index := range content {
			content[index] = byte('a' + filler.next(26))
		}
		name := fmt.Sprintf("%s/f%05d%s", directory, number, extensions[random.next(len(extensions))])
		if err := os.WriteFile(name, content, 0o644); err != nil {
			return err
		}
	}
	return nil
}
