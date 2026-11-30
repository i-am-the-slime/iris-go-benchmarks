// JSON diff: generate JSON trees, edit them slightly, pretty-print both and diff them.
package main

import (
	"fmt"
	"maps"
	"slices"
	"strconv"
	"strings"

	"holdout4/random"
)

type kind int

const (
	jNull kind = iota
	jBool
	jNumber
	jString
	jArray
	jObject
)

type json struct {
	kind   kind
	b      bool
	n      int
	s      string
	items  []*json
	fields map[string]*json
}

type change struct {
	what, path string
}

func keyName(n int) string  { return "field" + strconv.Itoa(n) }
func wordName(n int) string { return "word-" + strconv.Itoa(n*37) }

func sortedKeys(fields map[string]*json) []string {
	return slices.Sorted(maps.Keys(fields))
}

func pretty(b *strings.Builder, indent string, j *json) {
	inner := indent + "  "
	switch j.kind {
	case jNull:
		b.WriteString("null")
	case jBool:
		b.WriteString(strconv.FormatBool(j.b))
	case jNumber:
		b.WriteString(strconv.Itoa(j.n))
	case jString:
		b.WriteString("\"" + j.s + "\"")
	case jArray:
		if len(j.items) == 0 {
			b.WriteString("[]")
			return
		}
		b.WriteString("[\n")
		for i, item := range j.items {
			if i > 0 {
				b.WriteString(",\n")
			}
			b.WriteString(inner)
			pretty(b, inner, item)
		}
		b.WriteString("\n" + indent + "]")
	case jObject:
		if len(j.fields) == 0 {
			b.WriteString("{}")
			return
		}
		b.WriteString("{\n")
		for i, key := range sortedKeys(j.fields) {
			if i > 0 {
				b.WriteString(",\n")
			}
			b.WriteString(inner + "\"" + key + "\": ")
			pretty(b, inner, j.fields[key])
		}
		b.WriteString("\n" + indent + "}")
	}
}

func prettyString(j *json) string {
	var b strings.Builder
	pretty(&b, "", j)
	return b.String()
}

func equal(a, b *json) bool {
	if a.kind != b.kind {
		return false
	}
	switch a.kind {
	case jBool:
		return a.b == b.b
	case jNumber:
		return a.n == b.n
	case jString:
		return a.s == b.s
	case jArray:
		return slices.EqualFunc(a.items, b.items, equal)
	case jObject:
		return maps.EqualFunc(a.fields, b.fields, equal)
	}
	return true
}

func diff(path string, before, after *json, out []change) []change {
	switch {
	case before.kind == jObject && after.kind == jObject:
		keys := map[string]struct{}{}
		for k := range before.fields {
			keys[k] = struct{}{}
		}
		for k := range after.fields {
			keys[k] = struct{}{}
		}
		for _, key := range slices.Sorted(maps.Keys(keys)) {
			out = compareAt(path+"."+key, before.fields[key], after.fields[key], out)
		}
		return out
	case before.kind == jArray && after.kind == jArray:
		for i := range max(len(before.items), len(after.items)) {
			var old, new *json
			if i < len(before.items) {
				old = before.items[i]
			}
			if i < len(after.items) {
				new = after.items[i]
			}
			out = compareAt(path+"["+strconv.Itoa(i)+"]", old, new, out)
		}
		return out
	case equal(before, after):
		return out
	}
	return append(out, change{"changed", path})
}

func compareAt(path string, old, new *json, out []change) []change {
	switch {
	case old != nil && new != nil:
		return diff(path, old, new, out)
	case old != nil:
		return append(out, change{"removed", path})
	case new != nil:
		return append(out, change{"added", path})
	}
	return out
}

func generate(s *random.Stream, depth int) *json {
	bound := 6
	if depth >= 4 {
		bound = 4
	}
	switch s.Below(bound) {
	case 0:
		return &json{kind: jNull}
	case 1:
		return &json{kind: jBool, b: s.Below(2) == 0}
	case 2:
		return &json{kind: jNumber, n: s.Below(10000)}
	case 3:
		return &json{kind: jString, s: wordName(s.Below(50))}
	case 4:
		count := s.Below(6)
		items := make([]*json, count)
		for i := range items {
			items[i] = generate(s, depth+1)
		}
		return &json{kind: jArray, items: items}
	}
	count := s.Below(7)
	fields := map[string]*json{}
	for range count {
		key := keyName(s.Below(30))
		fields[key] = generate(s, depth+1)
	}
	return &json{kind: jObject, fields: fields}
}

func generateDocument(s *random.Stream) *json {
	count := s.Below(6) + 4
	fields := map[string]*json{}
	for range count {
		key := keyName(s.Below(30))
		fields[key] = generate(s, 1)
	}
	return &json{kind: jObject, fields: fields}
}

func edit(s *random.Stream, j *json) *json {
	roll := s.Below(20)
	switch {
	case roll == 0:
		return generate(s, 3)
	case roll == 1 && j.kind == jNumber:
		return &json{kind: jNumber, n: j.n + 1}
	case roll == 2 && j.kind == jObject:
		fields := maps.Clone(j.fields)
		delete(fields, keyName(s.Below(30)))
		return &json{kind: jObject, fields: fields}
	case roll == 3 && j.kind == jObject:
		fields := maps.Clone(j.fields)
		key := keyName(s.Below(30))
		fields[key] = generate(s, 3)
		return &json{kind: jObject, fields: fields}
	case roll == 4 && j.kind == jArray:
		return &json{kind: jArray, items: j.items[min(1, len(j.items)):]}
	case j.kind == jArray:
		items := make([]*json, len(j.items))
		for i, item := range j.items {
			items[i] = edit(s, item)
		}
		return &json{kind: jArray, items: items}
	case j.kind == jObject:
		fields := make(map[string]*json, len(j.fields))
		for _, key := range sortedKeys(j.fields) {
			fields[key] = edit(s, j.fields[key])
		}
		return &json{kind: jObject, fields: fields}
	}
	return j
}

func nodeCount(j *json) int {
	n := 1
	for _, item := range j.items {
		n += nodeCount(item)
	}
	for _, field := range j.fields {
		n += nodeCount(field)
	}
	return n
}

func main() {
	documentCount := random.Size(25000)
	var nodes, characters, checksum int
	var changes []change
	for seed := 1; seed <= documentCount; seed++ {
		original := generateDocument(random.NewStream(uint32(seed)))
		edited := edit(random.NewStream(uint32(seed*7+3)), original)
		nodes += nodeCount(original)
		text := prettyString(original)
		characters += len(text) + len(prettyString(edited))
		checksum = random.ChecksumStep(checksum, random.ChecksumString(text))
		changes = diff("$", original, edited, changes)
	}
	counts := map[string]int{}
	for _, c := range changes {
		counts[c.what]++
	}
	fmt.Printf("documents: %d\n", documentCount)
	fmt.Printf("nodes: %d\n", nodes)
	fmt.Printf("pretty characters: %d\n", characters)
	fmt.Printf("pretty checksum: %d\n", checksum)
	fmt.Printf("added: %d\n", counts["added"])
	fmt.Printf("removed: %d\n", counts["removed"])
	fmt.Printf("changed: %d\n", counts["changed"])
	for _, c := range changes[:min(4, len(changes))] {
		fmt.Printf("  %s %s\n", c.what, c.path)
	}
}
