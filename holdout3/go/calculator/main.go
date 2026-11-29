// Calculator: tokenizer, recursive-descent parser and evaluator for a tiny statement language in
// arithmetic modulo a prime, run over many generated programs.
//
// Fairness: the Go twin parses with a struct holding the token slice and a position instead of a
// parser monad, and errors are typed Go errors. The environment is a map[string]int where the
// PureScript uses Data.Map.
package main

import (
	"errors"
	"fmt"
	"strconv"
	"strings"

	"holdout3/random"
)

const modulus = 32749

func main() {
	programCount := random.Size(40000)
	stream := random.NewStream(20261129)
	sources := make([]string, programCount)
	for i := range sources {
		sources[i] = generateProgram(stream)
	}
	var s summary
	for _, source := range sources {
		printed, err := runProgram(source)
		s.record(printed, err)
	}
	fmt.Printf("programs: %d\n", programCount)
	fmt.Printf("succeeded: %d\n", s.succeeded)
	fmt.Printf("parse failures: %d\n", s.parseFailures)
	fmt.Printf("unknown variables: %d\n", s.unknownVariables)
	fmt.Printf("divisions by zero: %d\n", s.divisionsByZero)
	fmt.Printf("printed values: %d\n", s.printedValues)
	fmt.Printf("checksum: %d\n", s.checksum)
}

// ---------------------------------------------------------------------------------------------
// Tokens

type tokenKind int

const (
	tokNumber tokenKind = iota
	tokName
	tokSymbol
	tokUnexpected
)

type token struct {
	kind   tokenKind
	number int
	text   string
	symbol byte
}

func isDigit(c byte) bool  { return c >= '0' && c <= '9' }
func isLetter(c byte) bool { return c >= 'a' && c <= 'z' }

func tokenize(source string) []token {
	var tokens []token
	for i := 0; i < len(source); {
		c := source[i]
		switch {
		case c == ' ':
			i++
		case isDigit(c):
			start := i
			for i < len(source) && isDigit(source[i]) {
				i++
			}
			n, _ := strconv.Atoi(source[start:i])
			tokens = append(tokens, token{kind: tokNumber, number: n})
		case isLetter(c):
			start := i
			for i < len(source) && isLetter(source[i]) {
				i++
			}
			tokens = append(tokens, token{kind: tokName, text: source[start:i]})
		case strings.IndexByte("+-*/%<?:=()", c) >= 0:
			tokens = append(tokens, token{kind: tokSymbol, symbol: c})
			i++
		default:
			tokens = append(tokens, token{kind: tokUnexpected, symbol: c})
			i++
		}
	}
	return tokens
}

// ---------------------------------------------------------------------------------------------
// Syntax

type operator int

const (
	opPlus operator = iota
	opMinus
	opTimes
	opDivide
	opRemainder
	opLess
)

type expr interface {
	eval(env map[string]int) (int, error)
}

type literal struct{ value int }
type variable struct{ name string }
type binary struct {
	op          operator
	left, right expr
}
type choice struct{ condition, whenTrue, whenFalse expr }

type statement struct {
	print  bool
	target string
	value  expr
}

type parseError struct{ position int }

func (e *parseError) Error() string { return fmt.Sprintf("parse error at %d", e.position) }

type unknownVariableError struct{ name string }

func (e *unknownVariableError) Error() string { return "unknown variable " + e.name }

var errDivisionByZero = errors.New("division by zero")

// ---------------------------------------------------------------------------------------------
// Parser

type parser struct {
	tokens   []token
	position int
}

func (p *parser) peek() (token, bool) {
	if p.position < len(p.tokens) {
		return p.tokens[p.position], true
	}
	return token{}, false
}

func (p *parser) peekSymbol(c byte) bool {
	t, ok := p.peek()
	return ok && t.kind == tokSymbol && t.symbol == c
}

func (p *parser) fail() error { return &parseError{p.position} }

func (p *parser) expect(c byte) error {
	if !p.peekSymbol(c) {
		return p.fail()
	}
	p.position++
	return nil
}

func parseStatement(source string) (statement, error) {
	p := &parser{tokens: tokenize(source)}
	s, err := p.statement()
	if err != nil {
		return s, err
	}
	if p.position != len(p.tokens) {
		return s, p.fail()
	}
	return s, nil
}

func (p *parser) statement() (statement, error) {
	t, ok := p.peek()
	if !ok || t.kind != tokName {
		return statement{}, p.fail()
	}
	p.position++
	if t.text == "print" {
		e, err := p.expression()
		return statement{print: true, value: e}, err
	}
	if err := p.expect('='); err != nil {
		return statement{}, err
	}
	e, err := p.expression()
	return statement{target: t.text, value: e}, err
}

func (p *parser) expression() (expr, error) {
	condition, err := p.comparison()
	if err != nil {
		return nil, err
	}
	if !p.peekSymbol('?') {
		return condition, nil
	}
	p.position++
	whenTrue, err := p.expression()
	if err != nil {
		return nil, err
	}
	if err := p.expect(':'); err != nil {
		return nil, err
	}
	whenFalse, err := p.expression()
	if err != nil {
		return nil, err
	}
	return choice{condition, whenTrue, whenFalse}, nil
}

func (p *parser) comparison() (expr, error) {
	left, err := p.sum()
	if err != nil {
		return nil, err
	}
	if !p.peekSymbol('<') {
		return left, nil
	}
	p.position++
	right, err := p.sum()
	if err != nil {
		return nil, err
	}
	return binary{opLess, left, right}, nil
}

func (p *parser) sum() (expr, error) {
	left, err := p.product()
	if err != nil {
		return nil, err
	}
	for {
		var op operator
		switch {
		case p.peekSymbol('+'):
			op = opPlus
		case p.peekSymbol('-'):
			op = opMinus
		default:
			return left, nil
		}
		p.position++
		right, err := p.product()
		if err != nil {
			return nil, err
		}
		left = binary{op, left, right}
	}
}

func (p *parser) product() (expr, error) {
	left, err := p.atom()
	if err != nil {
		return nil, err
	}
	for {
		var op operator
		switch {
		case p.peekSymbol('*'):
			op = opTimes
		case p.peekSymbol('/'):
			op = opDivide
		case p.peekSymbol('%'):
			op = opRemainder
		default:
			return left, nil
		}
		p.position++
		right, err := p.atom()
		if err != nil {
			return nil, err
		}
		left = binary{op, left, right}
	}
}

func (p *parser) atom() (expr, error) {
	t, ok := p.peek()
	if !ok {
		return nil, p.fail()
	}
	switch {
	case t.kind == tokNumber:
		p.position++
		return literal{t.number}, nil
	case t.kind == tokName:
		p.position++
		return variable{t.text}, nil
	case t.kind == tokSymbol && t.symbol == '(':
		p.position++
		inner, err := p.expression()
		if err != nil {
			return nil, err
		}
		if err := p.expect(')'); err != nil {
			return nil, err
		}
		return inner, nil
	}
	return nil, p.fail()
}

// ---------------------------------------------------------------------------------------------
// Evaluation

func (l literal) eval(map[string]int) (int, error) { return l.value, nil }

func (v variable) eval(env map[string]int) (int, error) {
	value, ok := env[v.name]
	if !ok {
		return 0, &unknownVariableError{v.name}
	}
	return value, nil
}

func (b binary) eval(env map[string]int) (int, error) {
	x, err := b.left.eval(env)
	if err != nil {
		return 0, err
	}
	y, err := b.right.eval(env)
	if err != nil {
		return 0, err
	}
	switch b.op {
	case opPlus:
		return (x + y) % modulus, nil
	case opMinus:
		return ((x-y)%modulus + modulus) % modulus, nil
	case opTimes:
		return (x * y) % modulus, nil
	case opDivide:
		if y == 0 {
			return 0, errDivisionByZero
		}
		return x / y, nil
	case opRemainder:
		if y == 0 {
			return 0, errDivisionByZero
		}
		return x % y, nil
	default:
		if x < y {
			return 1, nil
		}
		return 0, nil
	}
}

func (c choice) eval(env map[string]int) (int, error) {
	decided, err := c.condition.eval(env)
	if err != nil {
		return 0, err
	}
	if decided != 0 {
		return c.whenTrue.eval(env)
	}
	return c.whenFalse.eval(env)
}

func runProgram(source string) ([]int, error) {
	env := map[string]int{}
	var printed []int
	for _, text := range strings.Split(source, ";") {
		s, err := parseStatement(text)
		if err != nil {
			return nil, err
		}
		value, err := s.value.eval(env)
		if err != nil {
			return nil, err
		}
		if s.print {
			printed = append(printed, value)
		} else {
			env[s.target] = value
		}
	}
	return printed, nil
}

// ---------------------------------------------------------------------------------------------
// Summary

type summary struct {
	succeeded, parseFailures, unknownVariables, divisionsByZero, printedValues, checksum int
}

func (s *summary) record(printed []int, err error) {
	var pe *parseError
	var ue *unknownVariableError
	switch {
	case err == nil:
		s.succeeded++
		s.printedValues += len(printed)
		for _, v := range printed {
			s.checksum = random.ChecksumStep(s.checksum, v)
		}
	case errors.As(err, &pe):
		s.parseFailures++
		s.checksum = random.ChecksumStep(s.checksum, pe.position)
	case errors.As(err, &ue):
		s.unknownVariables++
	default:
		s.divisionsByZero++
	}
}

// ---------------------------------------------------------------------------------------------
// Generation

var variableNames = []string{"alpha", "beta", "gamma", "delta", "epsilon", "zeta"}
var operatorTexts = []string{"+", "-", "*", "/", "%", "<"}

func generateProgram(s *random.Stream) string {
	parts := make([]string, 0, 14)
	for i := range 6 {
		parts = append(parts, variableNames[i]+" = "+strconv.Itoa(s.Below(100)))
	}
	for range 8 {
		parts = append(parts, generateStatement(s))
	}
	return strings.Join(parts, "; ")
}

func generateStatement(s *random.Stream) string {
	kind := s.Below(4)
	target := s.Below(6)
	body := generateExpression(s, 3)
	corruption := s.Below(40)
	var text string
	if kind == 0 {
		text = "print " + body
	} else {
		text = variableNames[target] + " = " + body
	}
	if corruption == 0 {
		text += " )"
	}
	return text
}

func generateExpression(s *random.Stream, depth int) string {
	bound := 6
	if depth == 0 {
		bound = 2
	}
	switch kind := s.Below(bound); kind {
	case 0:
		return strconv.Itoa(s.Below(100))
	case 1:
		return referencedVariable(s.Below(30))
	case 5:
		condition := generateExpression(s, depth-1)
		whenTrue := generateExpression(s, depth-1)
		whenFalse := generateExpression(s, depth-1)
		return "(" + condition + " ? " + whenTrue + " : " + whenFalse + ")"
	default:
		op := s.Below(6)
		left := generateExpression(s, depth-1)
		right := generateExpression(s, depth-1)
		parenthesise := s.Below(2)
		text := left + " " + operatorTexts[op] + " " + right
		if op == 5 || parenthesise == 0 {
			return "(" + text + ")"
		}
		return text
	}
}

func referencedVariable(pick int) string {
	if pick == 0 {
		return "omega"
	}
	return variableNames[pick%6]
}
