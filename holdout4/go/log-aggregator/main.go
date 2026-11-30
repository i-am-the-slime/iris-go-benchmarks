// Log aggregator: render key=value access-log lines, parse them back and aggregate.
package main

import (
	"fmt"
	"sort"
	"strconv"
	"strings"

	"holdout4/random"
)

var services = []string{"auth", "billing", "search", "catalog", "cart", "shipping"}
var resources = []string{"users", "orders", "items", "carts"}

type entry struct {
	hour, status, latency int
	service, route        string
}

type serviceStats struct{ requests, errors, totalLatency, slowest int }

func pad(n int) string {
	if n < 10 {
		return "0" + strconv.Itoa(n)
	}
	return strconv.Itoa(n)
}

func statusFrom(n int) int {
	switch m := n % 100; {
	case m < 80:
		return 200
	case m < 88:
		return 404
	case m < 92:
		return 301
	case m < 97:
		return 500
	default:
		return 503
	}
}

func logLine(row []int) string {
	clock, service, status, latency, path := row[0], row[1], row[2], row[3], row[4]
	code := statusFrom(status)
	var b strings.Builder
	b.WriteString("t=")
	b.WriteString(pad(clock % 86400 / 3600))
	b.WriteString(":")
	b.WriteString(pad(clock % 3600 / 60))
	b.WriteString(":")
	b.WriteString(pad(clock % 60))
	b.WriteString(" service=")
	b.WriteString(services[service%len(services)])
	if path%211 != 0 {
		b.WriteString(" status=")
		b.WriteString(strconv.Itoa(code))
	}
	b.WriteString(" latency=")
	switch {
	case latency%97 == 0:
		b.WriteString("slow")
	case code >= 500:
		b.WriteString(strconv.Itoa(1005 + latency%2000))
		b.WriteString("ms")
	default:
		b.WriteString(strconv.Itoa(5 + latency%2000))
		b.WriteString("ms")
	}
	b.WriteString(" path=")
	if path%10 == 0 {
		b.WriteString("/health")
	} else {
		b.WriteString("/api/")
		b.WriteString(resources[path/10%4])
		b.WriteString("/")
		b.WriteString(strconv.Itoa(path / 40 % 10000))
	}
	return b.String()
}

func routeOf(path string) string {
	segments := strings.Split(path, "/")
	for i, s := range segments {
		if _, err := strconv.Atoi(s); err == nil {
			segments[i] = ":id"
		}
	}
	return strings.Join(segments, "/")
}

func parseLine(line string) (entry, bool) {
	var e entry
	var clock, status, latency, path string
	var haveClock, haveService, haveStatus, haveLatency, havePath bool
	for _, field := range strings.Split(line, " ") {
		key, value, ok := strings.Cut(field, "=")
		if !ok {
			continue
		}
		switch key {
		case "t":
			clock, haveClock = value, true
		case "service":
			e.service, haveService = value, true
		case "status":
			status, haveStatus = value, true
		case "latency":
			latency, haveLatency = value, true
		case "path":
			path, havePath = value, true
		}
	}
	if !haveClock || !haveService || !haveStatus || !haveLatency || !havePath {
		return e, false
	}
	var err error
	hour, _, _ := strings.Cut(clock, ":")
	if e.hour, err = strconv.Atoi(hour); err != nil {
		return e, false
	}
	if e.status, err = strconv.Atoi(status); err != nil {
		return e, false
	}
	ms, ok := strings.CutSuffix(latency, "ms")
	if !ok {
		return e, false
	}
	if e.latency, err = strconv.Atoi(ms); err != nil {
		return e, false
	}
	e.route = routeOf(path)
	return e, true
}

func main() {
	lineCount := random.Size(700000)
	rows := random.Rows(77, lineCount, 5, 1000000)
	malformed := 0
	stats := map[string]*serviceStats{}
	statuses := map[int]int{}
	routes := map[string]int{}
	errorsByHour := map[int]int{}
	for _, row := range rows {
		e, ok := parseLine(logLine(row))
		if !ok {
			malformed++
			continue
		}
		s := stats[e.service]
		if s == nil {
			s = &serviceStats{}
			stats[e.service] = s
		}
		s.requests++
		s.totalLatency += e.latency
		s.slowest = max(s.slowest, e.latency)
		if e.status >= 500 {
			s.errors++
			errorsByHour[e.hour]++
		}
		statuses[e.status]++
		routes[e.route]++
	}

	fmt.Printf("lines: %d\n", lineCount)
	fmt.Printf("malformed: %d\n", malformed)
	names := make([]string, 0, len(stats))
	for name := range stats {
		names = append(names, name)
	}
	sort.Strings(names)
	for _, name := range names {
		s := stats[name]
		fmt.Printf("%s: %d requests, %d errors, avg %d ms, max %d ms\n", name, s.requests, s.errors, s.totalLatency/s.requests, s.slowest)
	}
	codes := make([]int, 0, len(statuses))
	for code := range statuses {
		codes = append(codes, code)
	}
	sort.Ints(codes)
	for _, code := range codes {
		fmt.Printf("status %d: %d\n", code, statuses[code])
	}
	type routeCount struct {
		route string
		count int
	}
	ranked := make([]routeCount, 0, len(routes))
	for route, count := range routes {
		ranked = append(ranked, routeCount{route, count})
	}
	sort.Slice(ranked, func(i, j int) bool {
		if ranked[i].count != ranked[j].count {
			return ranked[i].count > ranked[j].count
		}
		return ranked[i].route < ranked[j].route
	})
	for _, rc := range ranked[:min(3, len(ranked))] {
		fmt.Printf("route %s: %d\n", rc.route, rc.count)
	}
	worst, worstCount := -1, 0
	for hour := 0; hour < 24; hour++ {
		if count, ok := errorsByHour[hour]; ok && (worst < 0 || count > worstCount) {
			worst, worstCount = hour, count
		}
	}
	if worst < 0 {
		fmt.Println("worst hour: none")
	} else {
		fmt.Printf("worst hour: %d:00 with %d errors\n", worst, worstCount)
	}
}
