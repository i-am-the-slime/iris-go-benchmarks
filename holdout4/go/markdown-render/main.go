// Markdown render: headings, bullet lists and paragraphs with inline markup, rendered to HTML.
package main

import (
	"fmt"
	"strconv"
	"strings"

	"holdout4/random"
)

type inlineKind int

const (
	text inlineKind = iota
	emphasis
	strong
	code
	link
)

type inline struct {
	kind      inlineKind
	text, url string
}

type blockKind int

const (
	heading blockKind = iota
	bulletList
	paragraph
)

type block struct {
	kind    blockKind
	level   int
	inlines []inline
	items   [][]inline
}

var escaper = strings.NewReplacer("&", "&amp;", "<", "&lt;", ">", "&gt;")

func renderInlines(b *strings.Builder, inlines []inline) {
	for _, in := range inlines {
		switch in.kind {
		case text:
			escaper.WriteString(b, in.text)
		case emphasis:
			b.WriteString("<em>")
			escaper.WriteString(b, in.text)
			b.WriteString("</em>")
		case strong:
			b.WriteString("<strong>")
			escaper.WriteString(b, in.text)
			b.WriteString("</strong>")
		case code:
			b.WriteString("<code>")
			escaper.WriteString(b, in.text)
			b.WriteString("</code>")
		case link:
			b.WriteString("<a href=\"")
			escaper.WriteString(b, in.url)
			b.WriteString("\">")
			escaper.WriteString(b, in.text)
			b.WriteString("</a>")
		}
	}
}

func renderBlock(b *strings.Builder, bl block) {
	switch bl.kind {
	case heading:
		level := strconv.Itoa(bl.level)
		b.WriteString("<h" + level + ">")
		renderInlines(b, bl.inlines)
		b.WriteString("</h" + level + ">")
	case bulletList:
		b.WriteString("<ul>")
		for _, item := range bl.items {
			b.WriteString("<li>")
			renderInlines(b, item)
			b.WriteString("</li>")
		}
		b.WriteString("</ul>")
	case paragraph:
		b.WriteString("<p>")
		renderInlines(b, bl.inlines)
		b.WriteString("</p>")
	}
}

func parseInlines(source string) []inline {
	var parsed []inline
	textStart := 0
	closedBy := func(marker string, from int, kind inlineKind) (inline, int, bool) {
		end := strings.Index(source[from:], marker)
		if end < 0 {
			return inline{}, 0, false
		}
		end += from
		return inline{kind: kind, text: source[from:end]}, end + len(marker), true
	}
	for at := 0; at < len(source); {
		var in inline
		var next int
		var ok bool
		switch source[at] {
		case '*':
			if at+1 < len(source) && source[at+1] == '*' {
				in, next, ok = closedBy("**", at+2, strong)
			} else {
				in, next, ok = closedBy("*", at+1, emphasis)
			}
		case '`':
			in, next, ok = closedBy("`", at+1, code)
		case '[':
			if middle := strings.Index(source[at+1:], "]("); middle >= 0 {
				middle += at + 1
				if end := strings.Index(source[middle+2:], ")"); end >= 0 {
					end += middle + 2
					in, next, ok = inline{kind: link, text: source[at+1 : middle], url: source[middle+2 : end]}, end+1, true
				}
			}
		}
		if !ok {
			at++
			continue
		}
		if at > textStart {
			parsed = append(parsed, inline{kind: text, text: source[textStart:at]})
		}
		parsed = append(parsed, in)
		at, textStart = next, next
	}
	if len(source) > textStart {
		parsed = append(parsed, inline{kind: text, text: source[textStart:]})
	}
	return parsed
}

func parseDocument(source string) []block {
	var blocks []block
	var paragraphLines []string
	var items [][]inline
	flush := func() {
		if paragraphLines != nil {
			blocks = append(blocks, block{kind: paragraph, inlines: parseInlines(strings.Join(paragraphLines, " "))})
			paragraphLines = nil
		}
		if items != nil {
			blocks = append(blocks, block{kind: bulletList, items: items})
			items = nil
		}
	}
	for _, line := range strings.Split(source, "\n") {
		switch {
		case line == "":
			flush()
		case strings.HasPrefix(line, "- "):
			if paragraphLines != nil {
				flush()
			}
			items = append(items, parseInlines(line[2:]))
		case strings.HasPrefix(line, "#"):
			flush()
			level := len(line) - len(strings.TrimLeft(line, "#"))
			blocks = append(blocks, block{kind: heading, level: level, inlines: parseInlines(strings.TrimSpace(line[level:]))})
		default:
			if items != nil {
				flush()
			}
			paragraphLines = append(paragraphLines, line)
		}
	}
	flush()
	return blocks
}

var vocabulary = []string{
	"river", "lantern", "copper", "meadow", "signal", "harbor", "quiet", "engine", "ember", "velvet",
	"orbit", "thistle", "granite", "willow", "falcon", "pixel", "saddle", "cobalt", "tundra", "marble",
	"juniper", "anchor", "breeze", "cinder", "dune", "fable", "glacier", "hollow", "ivory", "jasper",
	"kettle", "lumen", "mosaic", "nectar", "opal", "prairie", "quartz", "ripple", "sparrow", "timber",
}

func decorate(choice int, word string) string {
	switch choice {
	case 0:
		return "*" + word + "*"
	case 1:
		return "**" + word + "**"
	case 2:
		return "`" + word + "`"
	case 3:
		return "[" + word + "](https://example.org/" + word + ")"
	case 4:
		return word + " & co"
	case 5:
		return "a<" + word + ">b"
	case 6:
		return "*" + word
	}
	return word
}

func sentence(wordCount, start, stride, style int) string {
	words := make([]string, wordCount)
	for k := range words {
		words[k] = decorate((style+k)%13, vocabulary[(start+k*(1+stride%17))%len(vocabulary)])
	}
	return strings.Join(words, " ")
}

func document(lineCount int) string {
	lines := make([]string, lineCount)
	for i, row := range random.Rows(5, lineCount, 4, 1000000) {
		kind, start, stride, style := row[0]%10, row[1], row[2], row[3]
		switch {
		case kind == 0:
			lines[i] = strings.Repeat("#", 1+start%3) + " " + sentence(4, start, stride, style)
		case kind < 4:
			lines[i] = "- " + sentence(6, start, stride, style)
		case kind < 9:
			lines[i] = sentence(10, start, stride, style)
		}
	}
	return strings.Join(lines, "\n")
}

func main() {
	lineCount := random.Size(250000)
	blocks := parseDocument(document(lineCount))
	var b strings.Builder
	var headings, lists, items, paragraphs, inlines int
	for i, bl := range blocks {
		if i > 0 {
			b.WriteByte('\n')
		}
		renderBlock(&b, bl)
		switch bl.kind {
		case heading:
			headings++
			inlines += len(bl.inlines)
		case bulletList:
			lists++
			items += len(bl.items)
			for _, item := range bl.items {
				inlines += len(item)
			}
		case paragraph:
			paragraphs++
			inlines += len(bl.inlines)
		}
	}
	html := b.String()
	fmt.Printf("lines: %d\n", lineCount)
	fmt.Printf("headings: %d\n", headings)
	fmt.Printf("lists: %d with %d items\n", lists, items)
	fmt.Printf("paragraphs: %d\n", paragraphs)
	fmt.Printf("inline elements: %d\n", inlines)
	fmt.Printf("html length: %d\n", len(html))
	fmt.Printf("html checksum: %d\n", random.ChecksumString(html))
}
