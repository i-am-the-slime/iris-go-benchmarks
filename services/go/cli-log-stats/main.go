// Reads an access log line by line and reports requests by status class, method and route,
// bytes sent and latency percentiles.
//
//	cli-log-stats --input access.log [--top 10] [--since 2026-11-30T12:00:00Z]
package main

import (
	"bufio"
	"cmp"
	"flag"
	"fmt"
	"io"
	"maps"
	"os"
	"slices"
	"strconv"
	"strings"
)

type entry struct {
	method, route string
	status        int
	bytes         int
	latency       int
}

func main() {
	input := flag.String("input", "-", "the log, - for standard input")
	top := flag.Int("top", 10, "how many routes to list")
	since := flag.String("since", "", "only lines at or after this time")
	flag.Parse()

	var reader io.Reader = os.Stdin
	if *input != "-" {
		file, err := os.Open(*input)
		if err != nil {
			fmt.Fprintln(os.Stderr, err)
			os.Exit(1)
		}
		defer file.Close()
		reader = file
	}

	lines, malformed, totalBytes := 0, 0, 0
	byClass := map[string]int{}
	byMethod := map[string]int{}
	byRoute := map[string]int{}
	serverErrors := map[string]int{}
	latencies := []int{}
	scanner := bufio.NewScanner(reader)
	for scanner.Scan() {
		lines++
		timestamp, request, ok := parseLine(scanner.Text())
		if !ok {
			malformed++
			continue
		}
		if timestamp < *since {
			continue
		}
		byClass[strconv.Itoa(request.status/100)+"xx"]++
		byMethod[request.method]++
		byRoute[request.route]++
		if request.status >= 500 {
			serverErrors[request.route]++
		}
		totalBytes += request.bytes
		latencies = append(latencies, request.latency)
	}
	slices.Sort(latencies)

	fmt.Printf("lines %d, malformed %d\n", lines, malformed)
	fmt.Printf("requests %d, bytes %d\n", len(latencies), totalBytes)
	fmt.Printf("status %s\n", counts(byClass))
	fmt.Printf("methods %s\n", counts(byMethod))
	fmt.Printf("latency us p50 %d, p90 %d, p99 %d, max %d\n", percentile(latencies, 50), percentile(latencies, 90), percentile(latencies, 99), percentile(latencies, 100))
	fmt.Printf("top routes\n")
	for _, route := range busiest(byRoute, *top) {
		fmt.Printf("  %8d  %s\n", byRoute[route], route)
	}
	fmt.Printf("server errors\n")
	for _, route := range busiest(serverErrors, *top) {
		fmt.Printf("  %8d  %s\n", serverErrors[route], route)
	}
}

// parseLine reads `time method path status bytes latency user`.
func parseLine(line string) (string, entry, bool) {
	fields := strings.Fields(line)
	if len(fields) != 7 {
		return "", entry{}, false
	}
	status, err1 := strconv.Atoi(fields[3])
	bytes, err2 := strconv.Atoi(fields[4])
	latency, err3 := strconv.Atoi(fields[5])
	if err1 != nil || err2 != nil || err3 != nil {
		return "", entry{}, false
	}
	return fields[0], entry{method: fields[1], route: routeOf(fields[2]), status: status, bytes: bytes, latency: latency}, true
}

// routeOf replaces the numbers in a path by `:id`.
func routeOf(path string) string {
	segments := strings.Split(path, "/")
	for index, segment := range segments {
		if _, err := strconv.Atoi(segment); err == nil {
			segments[index] = ":id"
		}
	}
	return strings.Join(segments, "/")
}

func counts(byName map[string]int) string {
	parts := []string{}
	for _, name := range slices.Sorted(maps.Keys(byName)) {
		parts = append(parts, fmt.Sprintf("%s %d", name, byName[name]))
	}
	return strings.Join(parts, ", ")
}

// busiest lists the names with the highest counts, ties by name.
func busiest(byName map[string]int, top int) []string {
	names := slices.Collect(maps.Keys(byName))
	slices.SortFunc(names, func(a, b string) int {
		return cmp.Or(cmp.Compare(byName[b], byName[a]), strings.Compare(a, b))
	})
	return names[:min(top, len(names))]
}

// percentile is the nearest-rank percentile of sorted numbers.
func percentile(sorted []int, rank int) int {
	if len(sorted) == 0 {
		return 0
	}
	return sorted[max(0, (len(sorted)*rank+99)/100-1)]
}
