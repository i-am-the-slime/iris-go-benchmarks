// Text justify: a generated corpus is split into words, wrapped greedily at 64 columns and every
// line but a paragraph's last is fully justified, wider gaps first.
//
// Fairness: the PureScript wraps with a foldl over a record that snocs onto arrays and builds
// each line from word and padding strings; the Go twin appends to slices and builds lines with a
// strings.Builder.
package main

import (
	"fmt"
	"strings"

	"holdout3/random"
)

const lineWidth = 64

var syllableTable = []string{"ka", "lo", "mir", "ten", "qua", "so", "ri", "bel", "an", "dor", "u", "fex", "pi", "nar", "ost", "e"}

func generateParagraph(s *random.Stream) string {
	wordCount := 40 + s.Below(80)
	words := make([]string, wordCount)
	for i := range words {
		syllables := 1 + s.Below(4)
		var b strings.Builder
		for range syllables {
			b.WriteString(syllableTable[s.Below(len(syllableTable))])
		}
		words[i] = b.String()
	}
	return strings.Join(words, " ")
}

func wrap(width int, words []string) [][]string {
	var finished [][]string
	var current []string
	currentWidth := 0
	for _, w := range words {
		switch {
		case len(current) == 0:
			current, currentWidth = []string{w}, len(w)
		case currentWidth+1+len(w) <= width:
			current = append(current, w)
			currentWidth += 1 + len(w)
		default:
			finished = append(finished, current)
			current, currentWidth = []string{w}, len(w)
		}
	}
	if len(current) > 0 {
		finished = append(finished, current)
	}
	return finished
}

func justify(width int, words []string) string {
	gaps := len(words) - 1
	letters := 0
	for _, w := range words {
		letters += len(w)
	}
	spaces := width - letters
	var b strings.Builder
	for i, w := range words {
		b.WriteString(w)
		if i < gaps {
			pad := spaces / gaps
			if i < spaces%gaps {
				pad++
			}
			b.WriteString(strings.Repeat(" ", pad))
		}
	}
	return b.String()
}

func typesetParagraph(width int, text string) []string {
	wrapped := wrap(width, strings.Split(text, " "))
	lines := make([]string, len(wrapped))
	for i, line := range wrapped {
		if i == len(wrapped)-1 {
			lines[i] = strings.Join(line, " ")
		} else {
			lines[i] = justify(width, line)
		}
	}
	return lines
}

func widestGap(line string) int {
	widest, run := 0, 0
	for i := 0; i < len(line); i++ {
		if line[i] == ' ' {
			run++
			widest = max(widest, run)
		} else {
			run = 0
		}
	}
	return widest
}

func main() {
	paragraphCount := random.Size(30000)
	stream := random.NewStream(8086)
	corpus := make([]string, paragraphCount)
	for i := range corpus {
		corpus[i] = generateParagraph(stream)
	}
	words := 0
	var lines []string
	for _, p := range corpus {
		words += len(strings.Split(p, " "))
		lines = append(lines, typesetParagraph(lineWidth, p)...)
	}
	full, characters, widest, checksum := 0, 0, 0, 0
	for _, line := range lines {
		if len(line) == lineWidth {
			full++
		}
		characters += len(line)
		widest = max(widest, widestGap(line))
		for i := 0; i < len(line); i++ {
			checksum = random.ChecksumStep(checksum, int(line[i]))
		}
	}
	fmt.Printf("paragraphs: %d\n", paragraphCount)
	fmt.Printf("words: %d\n", words)
	fmt.Printf("lines: %d\n", len(lines))
	fmt.Printf("full lines: %d\n", full)
	fmt.Printf("characters: %d\n", characters)
	fmt.Printf("widest gap: %d\n", widest)
	fmt.Printf("checksum: %d\n", checksum)
}
