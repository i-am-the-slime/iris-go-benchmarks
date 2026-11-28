// Word frequencies over a generated text: split it into words, fold case, strip punctuation,
// count every word in a map and report the most common ones.
package main

import (
	"cmp"
	"fmt"
	"slices"
	"strings"

	"holdout/random"
)

var syllables = []string{"ka", "lo", "mi", "ren", "to", "sa", "vi", "del", "an", "or", "qu", "ex", "ba", "ne", "tis", "mu"}

const vocabularySize = 3000

func randomVocabulary() []string {
	s := random.NewStream(77)
	vocabulary := make([]string, vocabularySize)
	for i := range vocabulary {
		parts := s.Below(2) + 2
		var b strings.Builder
		for range parts {
			b.WriteString(syllables[s.Below(len(syllables))])
		}
		vocabulary[i] = b.String()
	}
	return vocabulary
}

func randomLine(s *random.Stream, vocabulary []string) string {
	words := make([]string, s.Below(15)+1)
	for i := range words {
		first := s.Below(vocabularySize)
		second := s.Below(vocabularySize)
		style := s.Below(20)
		punctuation := s.Below(12)
		word := vocabulary[first*second/vocabularySize]
		switch {
		case style == 0:
			word = strings.ToUpper(word)
		case style < 5:
			word = strings.ToUpper(word[:1]) + word[1:]
		}
		switch punctuation {
		case 0:
			word += ","
		case 1:
			word += "."
		case 2:
			word += "!"
		case 3:
			word += "?"
		case 4:
			word = `"` + word + `"`
		case 5:
			word += ";"
		}
		words[i] = word
	}
	return strings.Join(words, " ")
}

func normalised(word string) string {
	return strings.Map(func(r rune) rune {
		if r >= 'a' && r <= 'z' {
			return r
		}
		return -1
	}, strings.ToLower(word))
}

func main() {
	lineCount := random.Size(300000)
	vocabulary := randomVocabulary()
	s := random.NewStream(5)
	lines := make([]string, lineCount)
	for i := range lines {
		lines[i] = randomLine(s, vocabulary)
	}
	text := strings.Join(lines, "\n")

	counts := make(map[string]int)
	total := 0
	for _, raw := range strings.Fields(text) {
		if word := normalised(raw); word != "" {
			counts[word]++
			total++
		}
	}

	type tally struct {
		word  string
		count int
	}
	tallies := make([]tally, 0, len(counts))
	for word, count := range counts {
		tallies = append(tallies, tally{word, count})
	}
	slices.SortFunc(tallies, func(a, b tally) int {
		return cmp.Or(cmp.Compare(b.count, a.count), cmp.Compare(a.word, b.word))
	})
	fmt.Printf("characters %d, words %d, distinct %d\n", len(text), total, len(counts))
	for _, t := range tallies[:min(10, len(tallies))] {
		fmt.Println(t.word, t.count)
	}
}
