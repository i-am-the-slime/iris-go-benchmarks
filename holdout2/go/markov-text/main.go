// A second-order Markov chain over the words of a generated corpus: count which word follows
// each pair of words, then babble as many words as the corpus has by rolling for each next
// word in proportion to those counts.
package main

import (
	"fmt"
	"slices"
	"strings"

	"holdout2/random"
)

type pair struct{ first, second string }

type follower struct {
	word  string
	count int
}

// followers are the words seen after a pair, each with how often, and how many there were in
// all.
type followers struct {
	total int
	words []follower
}

// buildChain reads the corpus as a ring, so that every pair has something after it.
func buildChain(corpus []string) map[pair]*followers {
	ring := append(slices.Clone(corpus), corpus[:2]...)
	counts := map[pair]map[string]int{}
	for i := 0; i+2 < len(ring); i++ {
		p := pair{ring[i], ring[i+1]}
		if counts[p] == nil {
			counts[p] = map[string]int{}
		}
		counts[p][ring[i+2]]++
	}
	chain := make(map[pair]*followers, len(counts))
	for p, nexts := range counts {
		f := &followers{}
		for word, count := range nexts {
			f.words = append(f.words, follower{word, count})
			f.total += count
		}
		slices.SortFunc(f.words, func(a, b follower) int { return strings.Compare(a.word, b.word) })
		chain[p] = f
	}
	return chain
}

func babble(chain map[pair]*followers, count int, start pair) []string {
	s := random.NewStream(77)
	words := make([]string, 0, count)
	p := start
	for range count {
		f := chain[p]
		roll := s.Below(f.total)
		word := ""
		for _, candidate := range f.words {
			if roll < candidate.count {
				word = candidate.word
				break
			}
			roll -= candidate.count
		}
		words = append(words, word)
		p = pair{p.second, word}
	}
	return words
}

// randomCorpus picks words from a vocabulary of 600, each near a spot that the word before
// decides.
func randomCorpus(wordCount int) []string {
	vocabulary := make([]string, 600)
	s := random.NewStream(7)
	for i := range vocabulary {
		vocabulary[i] = vocabularyWord(s)
	}
	corpus := make([]string, wordCount)
	s = random.NewStream(1066)
	previous := 0
	for i := range corpus {
		spread := s.Below(64)
		previous = (previous*17 + s.Below(spread+1)) % 600
		corpus[i] = vocabulary[previous]
	}
	return corpus
}

// vocabularyWord is one to three syllables of a consonant and a vowel.
func vocabularyWord(s *random.Stream) string {
	syllables := s.Below(3) + 1
	var b strings.Builder
	for range syllables {
		b.WriteByte("bcdfghklmnprstv"[s.Below(15)])
		b.WriteByte("aeiou"[s.Below(5)])
	}
	return b.String()
}

func main() {
	wordCount := random.Size(450000)
	corpus := randomCorpus(wordCount)
	chain := buildChain(corpus)
	babbled := babble(chain, wordCount, pair{corpus[0], corpus[1]})

	distinct := map[string]bool{}
	for _, word := range corpus {
		distinct[word] = true
	}
	triples := 0
	for _, f := range chain {
		triples += len(f.words)
	}
	lengthChecksum := 0
	said := map[string]int{}
	for _, word := range babbled {
		lengthChecksum = random.ChecksumStep(lengthChecksum, len(word))
		said[word]++
	}
	babbledPairs := map[pair]bool{}
	for i := 0; i+1 < len(babbled); i++ {
		babbledPairs[pair{babbled[i], babbled[i+1]}] = true
	}
	mostWord, mostCount := "", 0
	for word, count := range said {
		if count > mostCount || (count == mostCount && word < mostWord) {
			mostWord, mostCount = word, count
		}
	}

	fmt.Printf("corpus %d words, %d distinct\n", wordCount, len(distinct))
	fmt.Printf("chain %d pairs, %d triples\n", len(chain), triples)
	fmt.Printf("babbled %d words, length checksum %d\n", len(babbled), lengthChecksum)
	fmt.Printf("distinct pairs babbled %d\n", len(babbledPairs))
	fmt.Printf("most babbled %s %d\n", mostWord, mostCount)
}
