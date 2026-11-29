// Regex derivatives: Brzozowski-derivative matching of generated strings against eight patterns,
// with smart constructors that flatten, sort and deduplicate alternatives.
//
// Fairness: the PureScript keeps alternatives in a Data.Set ordered by a derived Ord; the Go twin
// keeps them in a sorted, deduplicated slice ordered by a hand-written structural compare. Neither
// side memoises derivatives.
package main

import (
	"cmp"
	"fmt"
	"slices"
	"strings"

	"holdout3/random"
)

type kind int

const (
	never kind = iota
	empty
	literal
	anyChar
	sequenceKind
	choiceKind
	repeatKind
)

type regex struct {
	kind         kind
	char         byte
	first, other *regex
	alternatives []*regex
}

var (
	neverRegex   = &regex{kind: never}
	emptyRegex   = &regex{kind: empty}
	anyCharRegex = &regex{kind: anyChar}
)

func lit(c byte) *regex { return &regex{kind: literal, char: c} }

func compareRegex(a, b *regex) int {
	if a == b {
		return 0
	}
	if c := cmp.Compare(a.kind, b.kind); c != 0 {
		return c
	}
	switch a.kind {
	case literal:
		return cmp.Compare(a.char, b.char)
	case sequenceKind:
		if c := compareRegex(a.first, b.first); c != 0 {
			return c
		}
		return compareRegex(a.other, b.other)
	case choiceKind:
		return slices.CompareFunc(a.alternatives, b.alternatives, compareRegex)
	case repeatKind:
		return compareRegex(a.first, b.first)
	}
	return 0
}

func sequence(first, second *regex) *regex {
	switch {
	case first.kind == never, second.kind == never:
		return neverRegex
	case first.kind == empty:
		return second
	case second.kind == empty:
		return first
	}
	return &regex{kind: sequenceKind, first: first, other: second}
}

func choice(alternatives ...*regex) *regex {
	var flat []*regex
	for _, r := range alternatives {
		switch r.kind {
		case choiceKind:
			flat = append(flat, r.alternatives...)
		case never:
		default:
			flat = append(flat, r)
		}
	}
	slices.SortFunc(flat, compareRegex)
	flat = slices.CompactFunc(flat, func(a, b *regex) bool { return compareRegex(a, b) == 0 })
	switch len(flat) {
	case 0:
		return neverRegex
	case 1:
		return flat[0]
	}
	return &regex{kind: choiceKind, alternatives: flat}
}

func repeat(r *regex) *regex {
	switch r.kind {
	case never, empty:
		return emptyRegex
	case repeatKind:
		return r
	}
	return &regex{kind: repeatKind, first: r}
}

func (r *regex) acceptsEmpty() bool {
	switch r.kind {
	case empty, repeatKind:
		return true
	case sequenceKind:
		return r.first.acceptsEmpty() && r.other.acceptsEmpty()
	case choiceKind:
		for _, a := range r.alternatives {
			if a.acceptsEmpty() {
				return true
			}
		}
	}
	return false
}

func (r *regex) derivative(c byte) *regex {
	switch r.kind {
	case literal:
		if r.char == c {
			return emptyRegex
		}
		return neverRegex
	case anyChar:
		return emptyRegex
	case sequenceKind:
		consumedByFirst := sequence(r.first.derivative(c), r.other)
		if r.first.acceptsEmpty() {
			return choice(consumedByFirst, r.other.derivative(c))
		}
		return consumedByFirst
	case choiceKind:
		derived := make([]*regex, len(r.alternatives))
		for i, a := range r.alternatives {
			derived[i] = a.derivative(c)
		}
		return choice(derived...)
	case repeatKind:
		return sequence(r.first.derivative(c), r)
	}
	return neverRegex
}

func matches(r *regex, input string) bool {
	for i := 0; i < len(input); i++ {
		r = r.derivative(input[i])
	}
	return r.acceptsEmpty()
}

func text(s string) *regex {
	r := emptyRegex
	for i := 0; i < len(s); i++ {
		r = sequence(r, lit(s[i]))
	}
	return r
}

func sequenceOf(parts ...*regex) *regex {
	r := emptyRegex
	for _, p := range parts {
		r = sequence(r, p)
	}
	return r
}

type pattern struct {
	name  string
	regex *regex
}

func patterns() []pattern {
	anything := repeat(anyCharRegex)
	return []pattern{
		{"ab-or-c repeated", repeat(choice(text("ab"), text("c")))},
		{"ends in abb", sequence(repeat(choice(text("a"), text("b"))), text("abb"))},
		{"contains abc", sequenceOf(anything, text("abc"), anything)},
		{"a then c then b", sequenceOf(text("a"), anything, text("c"), anything, text("b"))},
		{"doubled letters", repeat(choice(text("aa"), text("bb"), text("cc")))},
		{"a third from the end", sequenceOf(anything, text("a"), anyCharRegex, anyCharRegex)},
		{"no cc", sequence(repeat(choice(text("a"), text("b"), sequence(text("c"), choice(text("a"), text("b"))))), choice(emptyRegex, text("c")))},
		{"contains bab twice", sequenceOf(anything, text("bab"), anything, text("bab"), anything)},
	}
}

var chunks = []string{"a", "b", "c", "ab", "ba", "cc", "abb", "bab", "ca", "aa"}

func generateInputs(inputCount int) []string {
	numbers := random.Ints(4711, inputCount*41, 1000)
	inputs := make([]string, inputCount)
	for i := range inputs {
		start := i * 41
		pieceCount := 4 + numbers[start]%17
		var b strings.Builder
		for offset := 1; offset <= pieceCount; offset++ {
			b.WriteString(chunks[numbers[start+offset]%len(chunks)])
		}
		inputs[i] = b.String()
	}
	return inputs
}

func main() {
	inputCount := random.Size(20000)
	inputs := generateInputs(inputCount)
	characters := 0
	for _, in := range inputs {
		characters += len(in)
	}
	fmt.Printf("inputs: %d\n", inputCount)
	fmt.Printf("characters: %d\n", characters)
	checksum := 0
	for _, p := range patterns() {
		matching := 0
		for _, in := range inputs {
			if matches(p.regex, in) {
				matching++
			}
		}
		fmt.Printf("%s: %d\n", p.name, matching)
		checksum = random.ChecksumStep(checksum, matching)
	}
	fmt.Printf("checksum: %d\n", checksum)
}
