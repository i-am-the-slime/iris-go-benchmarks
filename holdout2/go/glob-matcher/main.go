// Shell-style globs matched against many file paths by backtracking: `*` is any run of
// characters within one path segment, `?` any one character but `/`, and `[abc]` one of those.
package main

import (
	"fmt"
	"strings"

	"holdout2/random"
)

type tokenKind int

const (
	literal tokenKind = iota
	anySingle
	anyRun
	oneOf
)

type token struct {
	kind    tokenKind
	char    byte
	members string
}

func parseGlob(glob string) []token {
	var tokens []token
	for i := 0; i < len(glob); i++ {
		switch glob[i] {
		case '*':
			tokens = append(tokens, token{kind: anyRun})
		case '?':
			tokens = append(tokens, token{kind: anySingle})
		case '[':
			end := strings.IndexByte(glob[i+1:], ']')
			tokens = append(tokens, token{kind: oneOf, members: glob[i+1 : i+1+end]})
			i += end + 1
		default:
			tokens = append(tokens, token{kind: literal, char: glob[i]})
		}
	}
	return tokens
}

// matches says whether the whole path matches, trying every length for each `*` from the
// shortest up.
func matches(tokens []token, path string) bool {
	if len(tokens) == 0 {
		return len(path) == 0
	}
	t := tokens[0]
	if t.kind == anyRun {
		return matches(tokens[1:], path) || (len(path) > 0 && path[0] != '/' && matches(tokens, path[1:]))
	}
	if len(path) == 0 || !accepts(t, path[0]) {
		return false
	}
	return matches(tokens[1:], path[1:])
}

func accepts(t token, c byte) bool {
	switch t.kind {
	case literal:
		return c == t.char
	case oneOf:
		return strings.IndexByte(t.members, c) >= 0
	default:
		return c != '/'
	}
}

// randomPath makes one to three directories, some of them well known, and a file with an
// extension.
func randomPath(s *random.Stream) string {
	wellKnown := []string{"src", "lib", "test", "docs"}
	extensions := []string{"go", "js", "md", "txt", "purs"}
	depth := s.Below(3)
	parts := make([]string, 0, depth+2)
	for range depth + 1 {
		choice := s.Below(6)
		if choice < len(wellKnown) {
			parts = append(parts, wellKnown[choice])
		} else {
			parts = append(parts, word(s))
		}
	}
	name := word(s)
	parts = append(parts, name+"."+extensions[s.Below(len(extensions))])
	return strings.Join(parts, "/")
}

// word is one to six letters from a to e.
func word(s *random.Stream) string {
	size := s.Below(6) + 1
	letters := make([]byte, size)
	for i := range letters {
		letters[i] = "abcde"[s.Below(5)]
	}
	return string(letters)
}

func main() {
	pathCount := random.Size(300000)
	s := random.NewStream(99)
	paths := make([]string, pathCount)
	for i := range paths {
		paths[i] = randomPath(s)
	}
	globs := []string{
		"src/*.go",
		"*/*.purs",
		"*/*/*.js",
		"?a*/*",
		"*/*[ab]*[cd]*.txt",
		"lib/*/*a*b*",
		"*/*/*e?.md",
		"test/*/*/*",
		"*/[abc]*.*",
		"*/*a*a*a*",
		"[de]*/*/*",
		"*/*/*/*.*s",
	}
	fmt.Printf("paths %d\n", pathCount)
	total := 0
	for _, glob := range globs {
		tokens := parseGlob(glob)
		count := 0
		for _, path := range paths {
			if matches(tokens, path) {
				count++
			}
		}
		total += count
		fmt.Printf("%s %d\n", glob, count)
	}
	fmt.Printf("matches in all %d\n", total)
}
