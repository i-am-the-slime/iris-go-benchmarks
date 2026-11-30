// String similarity: a spelling corrector shortlisting by shared trigrams, ranking by edit distance.
package main

import (
	"fmt"
	"strings"

	"holdout4/random"
)

var syllables = []string{
	"ka", "lo", "mi", "ren", "tor", "sa", "vu", "el", "dra", "qui", "zan", "po", "fe", "gil", "hon",
	"ix", "jo", "ble", "cra", "dun", "es", "fio", "gar", "ul", "nor", "pre", "sti", "ty", "wen", "ob",
}

const alphabet = "abcdefghijklmnopqrstuvwxyz"

func trigrams(word string) map[string]struct{} {
	padded := "$" + word + "$"
	grams := make(map[string]struct{}, len(padded))
	for at := 0; at+3 <= len(padded); at++ {
		grams[padded[at:at+3]] = struct{}{}
	}
	return grams
}

func editDistance(a, b string) int {
	previous := make([]int, len(b)+1)
	current := make([]int, len(b)+1)
	for j := range previous {
		previous[j] = j
	}
	for i := 0; i < len(a); i++ {
		current[0] = previous[0] + 1
		for j := 1; j <= len(b); j++ {
			cost := 1
			if a[i] == b[j-1] {
				cost = 0
			}
			current[j] = min(current[j-1]+1, previous[j]+1, previous[j-1]+cost)
		}
		previous, current = current, previous
	}
	return previous[len(b)]
}

func misspell(word string, row []int) string {
	edits := [][2]int{{row[2], row[4]}, {row[3], row[4] / 26}, {row[5], row[4] / 676}}
	for _, e := range edits[:row[1]%3] {
		position, letterCode := e[0], e[1]
		at := position % max(1, len(word))
		letter := string(alphabet[letterCode%26])
		switch position % 3 {
		case 0:
			word = word[:at] + letter + word[min(at+1, len(word)):]
		case 1:
			word = word[:at] + word[min(at+1, len(word)):]
		default:
			word = word[:at] + letter + word[at:]
		}
	}
	return word
}

func main() {
	queryCount := random.Size(22000)

	var words []string
	seen := map[string]bool{}
	for _, row := range random.Rows(303, 6000, 4, 1000000) {
		n := min(2+row[0]%3, 3)
		var b strings.Builder
		for _, s := range row[1 : 1+n] {
			b.WriteString(syllables[s%len(syllables)])
		}
		if w := b.String(); !seen[w] {
			seen[w] = true
			words = append(words, w)
		}
	}
	index := map[string][]int{}
	for i, w := range words {
		for gram := range trigrams(w) {
			index[gram] = append(index[gram], i)
		}
	}

	var noCandidates, corrected, totalDistance, compared, matchChecksum int
	shared := map[int]int{}
	for _, row := range random.Rows(808, queryCount, 6, 1000000) {
		original := row[0] % len(words)
		query := misspell(words[original], row)
		grams := trigrams(query)
		clear(shared)
		for gram := range grams {
			for _, w := range index[gram] {
				shared[w]++
			}
		}
		best, bestDistance, shortlisted := -1, 0, 0
		for w, count := range shared {
			if count*2 < len(grams) {
				continue
			}
			shortlisted++
			d := editDistance(query, words[w])
			if best < 0 || d < bestDistance || d == bestDistance && w < best {
				best, bestDistance = w, d
			}
		}
		if best < 0 {
			noCandidates++
			continue
		}
		if best == original {
			corrected++
		}
		totalDistance += bestDistance
		compared += shortlisted
		matchChecksum = random.ChecksumStep(matchChecksum, best)
	}
	fmt.Printf("dictionary: %d words, %d trigrams\n", len(words), len(index))
	fmt.Printf("queries: %d\n", queryCount)
	fmt.Printf("no candidates: %d\n", noCandidates)
	fmt.Printf("corrected to the original: %d\n", corrected)
	fmt.Printf("total distance: %d\n", totalDistance)
	fmt.Printf("words compared: %d\n", compared)
	fmt.Printf("match checksum: %d\n", matchChecksum)
}
