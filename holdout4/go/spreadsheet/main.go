// Spreadsheet: parse cell formulas, evaluate in dependency order, flag cycles and bad
// references, and recalculate the dependents of edited cells.
package main

import (
	"errors"
	"fmt"
	"sort"
	"strconv"
	"strings"

	"holdout4/random"
)

const modulus = 1000003

type cellError int

const (
	badReference cellError = iota
	divisionByZero
	cycle
	parseError
	errorKinds
)

var errorNames = [...]string{"#REF!", "#DIV/0!", "#CYCLE!", "#PARSE!"}

func (e cellError) Error() string { return errorNames[e] }

type exprKind int

const (
	literal exprKind = iota
	reference
	sumOf
	binary
)

type expr struct {
	kind        exprKind
	value       int
	name, to    string
	op          byte
	left, right *expr
}

type value struct {
	n   int
	err error
}

// Parsing

type token struct {
	kind   byte // 'n' number, 'a' name, 's' symbol
	number int
	text   string
	symbol byte
}

func tokenize(source string) []token {
	var tokens []token
	for at := 0; at < len(source); {
		c := source[at]
		switch {
		case c >= '0' && c <= '9':
			end := at
			for end < len(source) && source[end] >= '0' && source[end] <= '9' {
				end++
			}
			n, _ := strconv.Atoi(source[at:end])
			tokens = append(tokens, token{kind: 'n', number: n})
			at = end
		case c >= 'A' && c <= 'Z':
			end := at
			for end < len(source) && (source[end] >= 'A' && source[end] <= 'Z' || source[end] >= '0' && source[end] <= '9') {
				end++
			}
			tokens = append(tokens, token{kind: 'a', text: source[at:end]})
			at = end
		default:
			tokens = append(tokens, token{kind: 's', symbol: c})
			at++
		}
	}
	return tokens
}

type parser struct {
	tokens []token
	at     int
}

var errSyntax = errors.New("syntax")

func (p *parser) peekSymbol(symbols string) (byte, bool) {
	if p.at < len(p.tokens) && p.tokens[p.at].kind == 's' && strings.IndexByte(symbols, p.tokens[p.at].symbol) >= 0 {
		return p.tokens[p.at].symbol, true
	}
	return 0, false
}

func (p *parser) expression() (*expr, error) {
	left, err := p.term()
	if err != nil {
		return nil, err
	}
	for {
		op, ok := p.peekSymbol("+-")
		if !ok {
			return left, nil
		}
		p.at++
		right, err := p.term()
		if err != nil {
			return nil, err
		}
		left = &expr{kind: binary, op: op, left: left, right: right}
	}
}

func (p *parser) term() (*expr, error) {
	left, err := p.factor()
	if err != nil {
		return nil, err
	}
	for {
		op, ok := p.peekSymbol("*/")
		if !ok {
			return left, nil
		}
		p.at++
		right, err := p.factor()
		if err != nil {
			return nil, err
		}
		left = &expr{kind: binary, op: op, left: left, right: right}
	}
}

func (p *parser) factor() (*expr, error) {
	if p.at >= len(p.tokens) {
		return nil, errSyntax
	}
	t := p.tokens[p.at]
	p.at++
	switch {
	case t.kind == 'n':
		return &expr{kind: literal, value: t.number}, nil
	case t.kind == 'a' && t.text == "SUM":
		r := p.tokens[p.at:]
		if len(r) >= 5 && r[0].kind == 's' && r[0].symbol == '(' && r[1].kind == 'a' && r[2].kind == 's' && r[2].symbol == ':' && r[3].kind == 'a' && r[4].kind == 's' && r[4].symbol == ')' {
			p.at += 5
			return &expr{kind: sumOf, name: r[1].text, to: r[3].text}, nil
		}
		return nil, errSyntax
	case t.kind == 'a':
		return &expr{kind: reference, name: t.text}, nil
	case t.kind == 's' && t.symbol == '(':
		inner, err := p.expression()
		if err != nil {
			return nil, err
		}
		if _, ok := p.peekSymbol(")"); !ok {
			return nil, errSyntax
		}
		p.at++
		return inner, nil
	}
	return nil, errSyntax
}

func parseCell(source string) *expr {
	if formula, ok := strings.CutPrefix(source, "="); ok {
		p := &parser{tokens: tokenize(formula)}
		e, err := p.expression()
		if err != nil || p.at != len(p.tokens) {
			return nil
		}
		return e
	}
	n, err := strconv.Atoi(source)
	if err != nil {
		return nil
	}
	return &expr{kind: literal, value: n}
}

// Dependencies and evaluation

func cellRange(from, to string) []string {
	first, err1 := strconv.Atoi(from[1:])
	last, err2 := strconv.Atoi(to[1:])
	if err1 != nil || err2 != nil {
		return nil
	}
	var names []string
	for row := first; row <= last; row++ {
		names = append(names, from[:1]+strconv.Itoa(row))
	}
	return names
}

func references(e *expr, out []string) []string {
	switch e.kind {
	case reference:
		return append(out, e.name)
	case sumOf:
		return append(out, cellRange(e.name, e.to)...)
	case binary:
		return references(e.right, references(e.left, out))
	}
	return out
}

func evaluate(values map[string]value, e *expr) (int, error) {
	switch e.kind {
	case literal:
		return e.value, nil
	case reference:
		v, ok := values[e.name]
		if !ok {
			return 0, badReference
		}
		return v.n, v.err
	case sumOf:
		total := 0
		for _, name := range cellRange(e.name, e.to) {
			v, ok := values[name]
			if !ok {
				return 0, badReference
			}
			if v.err != nil {
				return 0, v.err
			}
			total = (total + v.n) % modulus
		}
		return total, nil
	}
	a, err := evaluate(values, e.left)
	if err != nil {
		return 0, err
	}
	b, err := evaluate(values, e.right)
	if err != nil {
		return 0, err
	}
	switch e.op {
	case '+':
		return (a + b) % modulus, nil
	case '-':
		return ((a-b)%modulus + modulus) % modulus, nil
	case '*':
		return a * b % modulus, nil
	}
	if b == 0 {
		return 0, divisionByZero
	}
	return a / b, nil
}

func evaluateCell(values map[string]value, sheet map[string]*expr, name string) {
	e := sheet[name]
	if e == nil {
		values[name] = value{err: parseError}
		return
	}
	n, err := evaluate(values, e)
	values[name] = value{n, err}
}

func checksum(values map[string]value, names []string) int {
	total := 0
	for _, name := range names {
		v := values[name]
		var ce cellError
		if errors.As(v.err, &ce) {
			total = random.ChecksumStep(total, int(errorNames[ce][1]))
		} else {
			total = random.ChecksumStep(total, v.n)
		}
	}
	return total
}

func cellName(column, row int) string {
	return string(rune('A'+column)) + strconv.Itoa(row)
}

func generateSheet(rowCount int) map[string]string {
	sheet := make(map[string]string, rowCount*8)
	reference := func(r, x int) string {
		if x%500 == 0 {
			return cellName(x/7%8, rowCount+5)
		}
		return cellName(x/7%8, r-1-x%min(r-1, 40))
	}
	for index, row := range random.Rows(31, rowCount*8, 4, 1000000) {
		r, c := index/8+1, index%8
		kind, a, b, d := row[0]%10, row[1], row[2], row[3]
		var source string
		switch {
		case r == 1 || kind < 3:
			source = strconv.Itoa(a % 1000)
		case r%400 == 0 && c == 0:
			source = "=B" + strconv.Itoa(r) + "+1"
		case r%400 == 0 && c == 1:
			source = "=A" + strconv.Itoa(r) + "*2"
		case d%293 == 0:
			source = "=" + reference(r, a) + "+"
		case kind < 5:
			source = "=" + reference(r, a) + "+" + reference(r, b)
		case kind == 5:
			source = "=" + reference(r, a) + "*" + strconv.Itoa(2+b%8)
		case kind == 6:
			source = "=SUM(" + cellName(a/7%8, max(1, r-1-b%30)) + ":" + cellName(a/7%8, r-1) + ")"
		case kind == 7:
			source = "=" + reference(r, a) + "/" + reference(r, b)
		case kind == 8:
			source = "=(" + reference(r, a) + "-" + reference(r, b) + ")*" + strconv.Itoa(1+d%5)
		default:
			source = "=" + reference(r, a) + "+" + strconv.Itoa(d%100) + "-" + reference(r, b)
		}
		sheet[cellName(c, r)] = source
	}
	return sheet
}

func main() {
	rowCount := random.Size(8000)
	sheet := map[string]*expr{}
	for name, source := range generateSheet(rowCount) {
		sheet[name] = parseCell(source)
	}
	names := make([]string, 0, len(sheet))
	for name := range sheet {
		names = append(names, name)
	}
	sort.Strings(names)

	dependents := map[string][]string{}
	waiting := map[string]int{}
	for _, name := range names {
		waiting[name] = 0
		if e := sheet[name]; e != nil {
			for _, need := range references(e, nil) {
				if _, ok := sheet[need]; ok {
					dependents[need] = append(dependents[need], name)
					waiting[name]++
				}
			}
		}
	}

	var ready []string
	for _, name := range names {
		if waiting[name] == 0 {
			ready = append(ready, name)
		}
	}
	var order []string
	waves := 0
	for len(ready) > 0 {
		waves++
		order = append(order, ready...)
		var freed []string
		for _, name := range ready {
			for _, d := range dependents[name] {
				waiting[d]--
				if waiting[d] == 0 {
					freed = append(freed, d)
				}
			}
		}
		ready = freed
	}

	values := make(map[string]value, len(sheet))
	for _, name := range order {
		evaluateCell(values, sheet, name)
	}
	for _, name := range names {
		if _, ok := values[name]; !ok {
			values[name] = value{err: cycle}
		}
	}

	var errorCount [errorKinds]int
	for _, v := range values {
		var ce cellError
		if errors.As(v.err, &ce) {
			errorCount[ce]++
		}
	}
	fmt.Printf("cells: %d\n", len(sheet))
	fmt.Printf("evaluation waves: %d\n", waves)
	for kind, count := range errorCount {
		if count > 0 {
			fmt.Printf("%s: %d\n", errorNames[kind], count)
		}
	}
	fmt.Printf("checksum: %d\n", checksum(values, names))

	for round := 1; round <= 5; round++ {
		affected := map[string]bool{}
		var frontier []string
		for column, v := range random.Ints(uint32(900+round), 8, 1000) {
			name := cellName(column, 1)
			sheet[name] = &expr{kind: literal, value: v}
			affected[name] = true
			frontier = append(frontier, name)
		}
		for len(frontier) > 0 {
			name := frontier[len(frontier)-1]
			frontier = frontier[:len(frontier)-1]
			for _, d := range dependents[name] {
				if !affected[d] {
					affected[d] = true
					frontier = append(frontier, d)
				}
			}
		}
		for _, name := range order {
			if affected[name] {
				evaluateCell(values, sheet, name)
			}
		}
		fmt.Printf("edit %d: %d cells recalculated, checksum %d\n", round, len(affected), checksum(values, names))
	}
}
