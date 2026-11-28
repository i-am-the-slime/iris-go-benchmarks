// A calculator for formulas over named quantities: tokenize, parse by recursive descent into a
// syntax tree, evaluate. Division truncates towards zero; dividing by zero is an error.
package main

import (
	"errors"
	"fmt"
	"strconv"
	"strings"

	"holdout/random"
)

var quantityNames = []string{"width", "height", "depth", "rate", "count", "price", "tax", "margin", "speed", "time", "volume", "weight", "total", "offset", "scale", "bonus"}

// Tokens

type tokenKind int

const (
	numberToken tokenKind = iota
	nameToken
	operatorToken
	openParenthesis
	closeParenthesis
)

type token struct {
	kind     tokenKind
	number   int
	name     string
	operator byte
}

func tokenize(text string) []token {
	var tokens []token
	i := 0
	for i < len(text) {
		c := text[i]
		switch {
		case isDigit(c):
			j := i
			for j < len(text) && isDigit(text[j]) {
				j++
			}
			n, _ := strconv.Atoi(text[i:j])
			tokens = append(tokens, token{kind: numberToken, number: n})
			i = j
		case isLetter(c):
			j := i
			for j < len(text) && isLetter(text[j]) {
				j++
			}
			tokens = append(tokens, token{kind: nameToken, name: text[i:j]})
			i = j
		case c == '+' || c == '-' || c == '*' || c == '/':
			tokens = append(tokens, token{kind: operatorToken, operator: c})
			i++
		case c == '(':
			tokens = append(tokens, token{kind: openParenthesis})
			i++
		case c == ')':
			tokens = append(tokens, token{kind: closeParenthesis})
			i++
		default:
			i++
		}
	}
	return tokens
}

func isDigit(c byte) bool  { return c >= '0' && c <= '9' }
func isLetter(c byte) bool { return c >= 'a' && c <= 'z' }

// Syntax tree

type expression interface {
	evaluate(values map[string]int) (int, error)
}

type literal int
type quantity string
type binary struct {
	operator    byte
	left, right expression
}

var errDivisionByZero = errors.New("division by zero")

func (l literal) evaluate(map[string]int) (int, error) { return int(l), nil }

func (q quantity) evaluate(values map[string]int) (int, error) {
	v, ok := values[string(q)]
	if !ok {
		return 0, fmt.Errorf("unknown quantity %s", string(q))
	}
	return v, nil
}

func (b binary) evaluate(values map[string]int) (int, error) {
	x, err := b.left.evaluate(values)
	if err != nil {
		return 0, err
	}
	y, err := b.right.evaluate(values)
	if err != nil {
		return 0, err
	}
	switch b.operator {
	case '+':
		return x + y, nil
	case '-':
		return x - y, nil
	case '*':
		return x * y, nil
	default:
		if y == 0 {
			return 0, errDivisionByZero
		}
		return x / y, nil
	}
}

// Parsing

type parser struct {
	tokens   []token
	position int
}

func parse(tokens []token) (expression, error) {
	p := &parser{tokens: tokens}
	e, err := p.parseSum()
	if err != nil {
		return nil, err
	}
	if p.position != len(tokens) {
		return nil, errors.New("unexpected token")
	}
	return e, nil
}

func (p *parser) peekOperator(operators string) (byte, bool) {
	if p.position < len(p.tokens) && p.tokens[p.position].kind == operatorToken && strings.IndexByte(operators, p.tokens[p.position].operator) >= 0 {
		return p.tokens[p.position].operator, true
	}
	return 0, false
}

func (p *parser) parseSum() (expression, error) {
	left, err := p.parseProduct()
	if err != nil {
		return nil, err
	}
	for {
		op, ok := p.peekOperator("+-")
		if !ok {
			return left, nil
		}
		p.position++
		right, err := p.parseProduct()
		if err != nil {
			return nil, err
		}
		left = binary{op, left, right}
	}
}

func (p *parser) parseProduct() (expression, error) {
	left, err := p.parseFactor()
	if err != nil {
		return nil, err
	}
	for {
		op, ok := p.peekOperator("*/")
		if !ok {
			return left, nil
		}
		p.position++
		right, err := p.parseFactor()
		if err != nil {
			return nil, err
		}
		left = binary{op, left, right}
	}
}

func (p *parser) parseFactor() (expression, error) {
	if p.position >= len(p.tokens) {
		return nil, errors.New("expected a number, a name or (")
	}
	t := p.tokens[p.position]
	p.position++
	switch t.kind {
	case numberToken:
		return literal(t.number), nil
	case nameToken:
		return quantity(t.name), nil
	case openParenthesis:
		inner, err := p.parseSum()
		if err != nil {
			return nil, err
		}
		if p.position >= len(p.tokens) || p.tokens[p.position].kind != closeParenthesis {
			return nil, errors.New("expected )")
		}
		p.position++
		return inner, nil
	}
	return nil, errors.New("expected a number, a name or (")
}

// Random formulas

func randomFormula(s *random.Stream) string {
	return strings.Join(randomSum(s, 1, nil), " ")
}

func randomSum(s *random.Stream, depth int, out []string) []string {
	return randomChain(s, 4, func(choice int) string {
		if choice < 2 {
			return "+"
		}
		return "-"
	}, func(out []string) []string { return randomFactorProduct(s, depth, out) }, out)
}

func randomFactorProduct(s *random.Stream, depth int, out []string) []string {
	return randomChain(s, 2, func(choice int) string {
		if choice == 3 {
			return "/"
		}
		return "*"
	}, func(out []string) []string { return randomFactor(s, depth, out) }, out)
}

// randomChain appends up to most operands, with an operator drawn before each after the first.
func randomChain(s *random.Stream, most int, operatorFor func(int) string, operand func([]string) []string, out []string) []string {
	extra := s.Below(most)
	out = operand(out)
	for range extra {
		out = append(out, operatorFor(s.Below(4)))
		out = operand(out)
	}
	return out
}

func randomFactor(s *random.Stream, depth int, out []string) []string {
	choice := s.Below(4)
	switch {
	case depth > 0 && choice == 0:
		out = append(out, "(")
		out = randomSum(s, depth-1, out)
		return append(out, ")")
	case choice == 1:
		return append(out, strconv.Itoa(s.Below(10)))
	default:
		return append(out, quantityNames[s.Below(16)])
	}
}

func main() {
	formulaCount := random.Size(200000)
	values := make(map[string]int)
	for i, name := range quantityNames {
		values[name] = 1 + i%9
	}
	stream := random.NewStream(2024)
	formulas := make([]string, formulaCount)
	for i := range formulas {
		formulas[i] = randomFormula(stream)
	}

	tokenCount, divisionsByZero, checksum := 0, 0, 0
	for i, formula := range formulas {
		tokens := tokenize(formula)
		tokenCount += len(tokens)
		e, err := parse(tokens)
		var value int
		if err == nil {
			value, err = e.evaluate(values)
		}
		if i == 0 {
			if err != nil {
				fmt.Printf("%s = error: %v\n", formula, err)
			} else {
				fmt.Printf("%s = %d\n", formula, value)
			}
		}
		if err != nil {
			divisionsByZero++
			continue
		}
		checksum = random.ChecksumStep(checksum, max(value, -value))
	}
	fmt.Printf("formulas %d, tokens %d, divisions by zero %d\n", formulaCount, tokenCount, divisionsByZero)
	fmt.Printf("checksum %d\n", checksum)
}
