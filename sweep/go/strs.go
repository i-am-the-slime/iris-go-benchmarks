package main

import (
	"strconv"
	"strings"
	"unicode/utf16"
	"unicode/utf8"
)

func showNumber(x float64) string {
	s := strconv.FormatFloat(x, 'f', -1, 64)
	if !strings.ContainsAny(s, ".eE") {
		s += ".0"
	}
	return s
}

func stringSections() {
	words := func(n int) []string { return randomWords(31, n) }
	text := func(n int) string { return randomText(32, n) }
	numbers := func(n int) []int { return randomInts(33, n, 100000) }
	countA := func(s string) int {
		found := 0
		for _, r := range s {
			if r == 'a' {
				found++
			}
		}
		return found
	}
	mapWords := func(f func(string) string) func([]string) []string {
		return func(ws []string) []string {
			out := make([]string, len(ws))
			for i, w := range ws {
				out[i] = f(w)
			}
			return out
		}
	}
	countWords := func(p func(string) bool) func([]string) int {
		return func(ws []string) int {
			count := 0
			for _, w := range ws {
				if p(w) {
					count++
				}
			}
			return count
		}
	}

	section("string.length-codepoints", 100000, words, func(ws []string) int {
		total := 0
		for _, w := range ws {
			total += utf8.RuneCountInString(w)
		}
		return total
	}, identity)
	section("string.length-codeunits", 100000, words, func(ws []string) int {
		total := 0
		for _, w := range ws {
			total += utf16Length(w)
		}
		return total
	}, identity)
	section("string.length-nonascii", 100000, func(n int) []string {
		ws := words(n)
		for i, w := range ws {
			ws[i] = strings.ReplaceAll(w, "p", "é")
		}
		return ws
	}, func(ws []string) int {
		total := 0
		for _, w := range ws {
			total += utf8.RuneCountInString(w)
		}
		return total
	}, identity)
	section("string.charAt-scan", 10000, text, func(s string) int {
		found := 0
		for i := 0; i < len(s); i++ {
			if s[i] == 'a' {
				found++
			}
		}
		return found
	}, identity)
	section("string.codePointAt-scan", 1000, text, countA, identity)
	section("string.toCharArray-roundtrip", 100000, text, func(s string) string { return string([]byte(s)) }, digestString)
	section("string.toCodePointArray-roundtrip", 100000, text, func(s string) string { return string([]rune(s)) }, digestString)
	section("string.split", 100000, text, func(s string) []string { return strings.Split(s, " ") }, digestStrings)
	section("string.joinWith", 100000, words, func(ws []string) string { return strings.Join(ws, " ") }, digestString)
	section("string.replace-first", 100000, words, func(ws []string) []string {
		out := make([]string, len(ws))
		for i, w := range ws {
			out[i] = strings.Replace(w, "a", "A", 1)
		}
		return out
	}, digestStrings)
	section("string.replaceAll", 100000, text, func(s string) string { return strings.ReplaceAll(s, "ab", "X") }, digestString)
	section("string.indexOf-all", 100000, text, func(s string) int {
		found, start := 0, 0
		for {
			at := strings.Index(s[start:], "ab")
			if at < 0 {
				return found
			}
			found++
			start += at + 2
		}
	}, identity)
	section("string.indexOf-words", 100000, words, func(ws []string) int {
		count := 0
		for _, w := range ws {
			if strings.Index(w, "ab") >= 0 {
				count++
			}
		}
		return count
	}, identity)
	section("string.contains", 100000, words, func(ws []string) int {
		count := 0
		for _, w := range ws {
			if strings.Contains(w, "ab") {
				count++
			}
		}
		return count
	}, identity)
	section("string.toUpper", 100000, text, strings.ToUpper, digestString)
	section("string.toLower", 100000, func(n int) string { return strings.ToUpper(text(n)) }, strings.ToLower, digestString)
	section("string.trim", 100000, func(n int) []string {
		ws := words(n)
		for i, w := range ws {
			ws[i] = "  " + w + " "
		}
		return ws
	}, func(ws []string) []string {
		out := make([]string, len(ws))
		for i, w := range ws {
			out[i] = strings.TrimSpace(w)
		}
		return out
	}, digestStrings)
	section("string.take-drop-codeunits", 100000, words, func(ws []string) []string {
		out := make([]string, len(ws))
		for i, w := range ws {
			out[i] = w[:utf16Offset(w, 2)] + w[utf16Offset(w, 3):]
		}
		return out
	}, digestStrings)
	section("string.take-drop-codepoints", 100000, words, func(ws []string) []string {
		out := make([]string, len(ws))
		for i, w := range ws {
			r := []rune(w)
			out[i] = string(r[:min(2, len(r))]) + string(r[min(3, len(r)):])
		}
		return out
	}, digestStrings)
	section("string.concat-loop", 2000, words, func(ws []string) string {
		var b strings.Builder
		for _, w := range ws {
			b.WriteString(w)
		}
		return b.String()
	}, digestString)
	section("string.append-build", 100000, words, func(ws []string) []string {
		out := make([]string, len(ws))
		for i, w := range ws {
			out[i] = "<" + w + ">"
		}
		return out
	}, digestStrings)
	section("string.show-int", 100000, numbers, func(xs []int) []string {
		out := make([]string, len(xs))
		for i, x := range xs {
			out[i] = strconv.Itoa(x)
		}
		return out
	}, digestStrings)
	section("string.show-number", 100000, func(n int) []float64 { return randomNumbers(34, n) }, func(xs []float64) []string {
		out := make([]string, len(xs))
		for i, x := range xs {
			out[i] = showNumber(x)
		}
		return out
	}, digestStrings)
	section("string.parse-int", 100000, func(n int) string {
		xs := numbers(n)
		parts := make([]string, len(xs))
		for i, x := range xs {
			parts[i] = strconv.Itoa(x)
		}
		return strings.Join(parts, ",")
	}, func(s string) []int {
		parts := strings.Split(s, ",")
		out := make([]int, len(parts))
		for i, p := range parts {
			out[i], _ = strconv.Atoi(p)
		}
		return out
	}, digestInts)
	section("string.uncons-codepoints", 2000, text, countA, identity)
	section("string.uncons-codeunits", 2000, text, func(s string) int {
		found := 0
		for i := 0; i < len(s); i++ {
			if s[i] == 'a' {
				found++
			}
		}
		return found
	}, identity)
	section("string.slice-scan", 100000, text, func(s string) int {
		found := 0
		for t := 0; t < len(s)/3; t++ {
			if s[t*3:t*3+2] == "ab" {
				found++
			}
		}
		return found
	}, identity)
	section("string.equality", 100000, words, func(ws []string) int {
		count := 0
		for i := 0; i+1 < len(ws); i++ {
			if ws[i] == ws[i+1] {
				count++
			}
		}
		return count
	}, identity)
	section("string.stripPrefix", 100000, words, func(ws []string) int {
		count := 0
		for _, w := range ws {
			if _, found := strings.CutPrefix(w, "a"); found {
				count++
			}
		}
		return count
	}, identity)
	_, _ = mapWords, countWords
	section("string.compare-sorted", 100000, words, func(ws []string) int {
		count := 0
		for i := 0; i+1 < len(ws); i++ {
			if ws[i] < ws[i+1] {
				count++
			}
		}
		return count
	}, identity)
}

// utf16Length counts the UTF-16 code units in s with one pass over its bytes:
// every byte that starts a character is one unit, and the lead byte of a
// four-byte sequence is one more, for the second half of its surrogate pair.
func utf16Length(s string) int {
	units := 0
	for i := 0; i < len(s); i++ {
		b := s[i]
		if b&0xC0 != 0x80 {
			units++
		}
		if b >= 0xF0 {
			units++
		}
	}
	return units
}

// utf16Offset is the byte offset of the first character after the first units
// UTF-16 code units of s.
func utf16Offset(s string, units int) int {
	for i, r := range s {
		if units <= 0 {
			return i
		}
		units -= utf16.RuneLen(r)
	}
	return len(s)
}
