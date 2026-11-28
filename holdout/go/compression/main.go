// Two compressors and their round trips: LZ77 over a server log, each token pointing back into a
// sliding window for the longest earlier match, and run-length encoding over the scanlines of an
// image. Both decompress back to exactly what went in.
package main

import (
	"bytes"
	"fmt"
	"slices"
	"strconv"
	"strings"

	"holdout/random"
)

// A token repeats length bytes starting offset back, then adds next.
type token struct {
	offset, length int
	next           byte
}

const (
	windowSize   = 2048
	longestMatch = 255
)

// compress takes the longest match in the window, the nearest one of those that are as long, and
// always leaves a byte over to end the token with.
func compress(text []byte) []token {
	var tokens []token
	for position := 0; position < len(text); {
		bestOffset, bestLength := 0, 0
		for offset := 1; offset <= min(position, windowSize); offset++ {
			from := position - offset
			length := 0
			for length < longestMatch && position+length < len(text)-1 && text[from+length] == text[position+length] {
				length++
			}
			if length > bestLength {
				bestOffset, bestLength = offset, length
			}
		}
		tokens = append(tokens, token{bestOffset, bestLength, text[position+bestLength]})
		position += bestLength + 1
	}
	return tokens
}

func decompress(tokens []token) []byte {
	var out []byte
	for _, t := range tokens {
		start := len(out)
		for i := range t.length {
			out = append(out, out[start-t.offset+i])
		}
		out = append(out, t.next)
	}
	return out
}

type run struct{ colour, count int }

func encodeRuns(pixels []int) []run {
	var runs []run
	for _, p := range pixels {
		if len(runs) > 0 && runs[len(runs)-1].colour == p {
			runs[len(runs)-1].count++
		} else {
			runs = append(runs, run{p, 1})
		}
	}
	return runs
}

func decodeRuns(runs []run) []int {
	var pixels []int
	for _, r := range runs {
		for range r.count {
			pixels = append(pixels, r.colour)
		}
	}
	return pixels
}

var (
	methods   = []string{"GET", "GET", "POST", "DELETE"}
	resources = []string{"users", "orders", "invoices", "products", "sessions", "carts"}
	statuses  = []string{"200", "200", "200", "201", "404", "500"}
)

func randomLogLine(s *random.Stream) string {
	method := methods[s.Below(len(methods))]
	resource := resources[s.Below(len(resources))]
	id := s.Below(1000)
	status := statuses[s.Below(len(statuses))]
	milliseconds := s.Below(300)
	return method + " /api/" + resource + "/" + strconv.Itoa(id) + " " + status + " " + strconv.Itoa(milliseconds) + "ms"
}

func main() {
	lineCount := random.Size(20000)
	s := random.NewStream(3)
	lines := make([]string, lineCount)
	for i := range lines {
		lines[i] = randomLogLine(s)
	}
	text := []byte(strings.Join(lines, "\n"))
	tokens := compress(text)
	longest := 0
	for _, t := range tokens {
		longest = max(longest, t.length)
	}
	fmt.Printf("log: %d characters in %d tokens, longest match %d, round trip %t\n", len(text), len(tokens), longest, bytes.Equal(decompress(tokens), text))

	s = random.NewStream(4)
	var pixels []int
	for range lineCount * 5 {
		colour := s.Below(4)
		count := s.Below(30) + 1
		for range count {
			pixels = append(pixels, colour)
		}
	}
	runs := encodeRuns(pixels)
	fmt.Printf("image: %d pixels in %d runs, round trip %t\n", len(pixels), len(runs), slices.Equal(decodeRuns(runs), pixels))
}
