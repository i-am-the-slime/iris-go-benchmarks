// A JSON serializer: random documents of nested objects and arrays, written out both compact and
// pretty-printed with two-space indentation, with strings escaped on the way.
package main

import (
	"fmt"
	"strconv"
	"strings"

	"holdout/random"
)

// A value is nil, bool, int, string, []any or []field.
type field struct {
	key   string
	value any
}

var (
	keys       = []string{"id", "name", "type", "tags", "price", "items", "owner", "created", "status", "children", "meta", "value"}
	words      = []string{"alpha", "bravo", "charlie", "delta", "echo", "foxtrot", "golf", "hotel", "india", "juliett"}
	separators = []string{" ", " ", "-", "\"", "\n", "\\", "\t", "/"}
)

func randomJSON(s *random.Stream, depth int) any {
	kinds := 8
	if depth == 0 {
		kinds = 4
	}
	switch s.Below(kinds) {
	case 0:
		return nil
	case 1:
		return s.Below(2) == 1
	case 2:
		return s.Below(2000001) - 1000000
	case 3:
		first := words[s.Below(len(words))]
		separator := separators[s.Below(len(separators))]
		return first + separator + words[s.Below(len(words))]
	case 4, 5:
		items := make([]any, s.Below(7))
		for i := range items {
			items[i] = randomJSON(s, depth-1)
		}
		return items
	default:
		fields := make([]field, s.Below(7))
		for i := range fields {
			key := keys[s.Below(len(keys))]
			fields[i] = field{key, randomJSON(s, depth-1)}
		}
		return fields
	}
}

func writeQuoted(b *strings.Builder, text string) {
	b.WriteByte('"')
	for i := 0; i < len(text); i++ {
		switch c := text[i]; c {
		case '\\':
			b.WriteString(`\\`)
		case '"':
			b.WriteString(`\"`)
		case '\n':
			b.WriteString(`\n`)
		case '\t':
			b.WriteString(`\t`)
		default:
			b.WriteByte(c)
		}
	}
	b.WriteByte('"')
}

func writeScalar(b *strings.Builder, v any) {
	switch v := v.(type) {
	case nil:
		b.WriteString("null")
	case bool:
		b.WriteString(strconv.FormatBool(v))
	case int:
		b.WriteString(strconv.Itoa(v))
	case string:
		writeQuoted(b, v)
	}
}

func render(b *strings.Builder, v any) {
	switch v := v.(type) {
	case []any:
		b.WriteByte('[')
		for i, item := range v {
			if i > 0 {
				b.WriteByte(',')
			}
			render(b, item)
		}
		b.WriteByte(']')
	case []field:
		b.WriteByte('{')
		for i, f := range v {
			if i > 0 {
				b.WriteByte(',')
			}
			writeQuoted(b, f.key)
			b.WriteByte(':')
			render(b, f.value)
		}
		b.WriteByte('}')
	default:
		writeScalar(b, v)
	}
}

func prettyPrint(b *strings.Builder, v any, level int) {
	inner := strings.Repeat("  ", level+1)
	switch v := v.(type) {
	case []any:
		if len(v) == 0 {
			b.WriteString("[]")
			return
		}
		b.WriteString("[\n")
		for i, item := range v {
			if i > 0 {
				b.WriteString(",\n")
			}
			b.WriteString(inner)
			prettyPrint(b, item, level+1)
		}
		b.WriteString("\n" + strings.Repeat("  ", level) + "]")
	case []field:
		if len(v) == 0 {
			b.WriteString("{}")
			return
		}
		b.WriteString("{\n")
		for i, f := range v {
			if i > 0 {
				b.WriteString(",\n")
			}
			b.WriteString(inner)
			writeQuoted(b, f.key)
			b.WriteString(": ")
			prettyPrint(b, f.value, level+1)
		}
		b.WriteString("\n" + strings.Repeat("  ", level) + "}")
	default:
		writeScalar(b, v)
	}
}

func pretty(v any) string {
	var b strings.Builder
	prettyPrint(&b, v, 0)
	return b.String()
}

func compact(v any) string {
	var b strings.Builder
	render(&b, v)
	return b.String()
}

func main() {
	documentCount := random.Size(20000)
	stream := random.NewStream(99)
	documents := make([]any, documentCount)
	for i := range documents {
		documents[i] = randomJSON(stream, 7)
	}
	fmt.Println(pretty(randomJSON(random.NewStream(13), 2)))

	compactCharacters, prettyCharacters, lines, checksum := 0, 0, 0, 0
	for _, document := range documents {
		compactCharacters += len(compact(document))
		text := pretty(document)
		prettyCharacters += len(text)
		lines += strings.Count(text, "\n") + 1
		textChecksum := 0
		for i := 0; i < len(text); i++ {
			textChecksum = random.ChecksumStep(textChecksum, int(text[i]))
		}
		checksum = random.ChecksumStep(checksum, textChecksum)
	}
	fmt.Println("documents", documentCount)
	fmt.Println("compact characters", compactCharacters)
	fmt.Printf("pretty characters %d, lines %d\n", prettyCharacters, lines)
	fmt.Println("checksum", checksum)
}
