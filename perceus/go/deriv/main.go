package main

import (
	"fmt"

	"perceus/common"
)

type Kind uint8

const (
	Val Kind = iota
	Var
	Add
	Mul
	Pow
	Ln
)

// Expr is an immutable expression node; l and r are used by the binary kinds, l by Ln.
type Expr struct {
	kind Kind
	n    int
	name string
	l, r *Expr
}

func val(n int) *Expr         { return &Expr{kind: Val, n: n} }
func isVal(e *Expr, n int) bool { return e.kind == Val && e.n == n }

func pown(a, n int) int {
	switch n {
	case 0:
		return 1
	case 1:
		return a
	}
	b := pown(a, n/2)
	if n%2 == 0 {
		return b * b
	}
	return b * b * a
}

func add(a, b *Expr) *Expr {
	switch {
	case a.kind == Val && b.kind == Val:
		return val(a.n + b.n)
	case isVal(a, 0):
		return b
	case isVal(b, 0):
		return a
	case b.kind == Val:
		return add(b, a)
	case a.kind == Val && b.kind == Add && b.l.kind == Val:
		return add(val(a.n+b.l.n), b.r)
	case b.kind == Add && b.l.kind == Val:
		return add(b.l, add(a, b.r))
	case a.kind == Add:
		return add(a.l, add(a.r, b))
	}
	return &Expr{kind: Add, l: a, r: b}
}

func mul(a, b *Expr) *Expr {
	switch {
	case a.kind == Val && b.kind == Val:
		return val(a.n * b.n)
	case isVal(a, 0), isVal(b, 0):
		return val(0)
	case isVal(a, 1):
		return b
	case isVal(b, 1):
		return a
	case b.kind == Val:
		return mul(b, a)
	case a.kind == Val && b.kind == Mul && b.l.kind == Val:
		return mul(val(a.n*b.l.n), b.r)
	case b.kind == Mul && b.l.kind == Val:
		return mul(b.l, mul(a, b.r))
	case a.kind == Mul:
		return mul(a.l, mul(a.r, b))
	}
	return &Expr{kind: Mul, l: a, r: b}
}

func pow(a, b *Expr) *Expr {
	switch {
	case a.kind == Val && b.kind == Val:
		return val(pown(a.n, b.n))
	case isVal(b, 0):
		return val(1)
	case isVal(b, 1):
		return a
	case isVal(a, 0):
		return val(0)
	}
	return &Expr{kind: Pow, l: a, r: b}
}

func ln(f *Expr) *Expr {
	if isVal(f, 1) {
		return val(0)
	}
	return &Expr{kind: Ln, l: f}
}

func d(x string, e *Expr) *Expr {
	switch e.kind {
	case Val:
		return val(0)
	case Var:
		if x == e.name {
			return val(1)
		}
		return val(0)
	case Add:
		return add(d(x, e.l), d(x, e.r))
	case Mul:
		return add(mul(e.l, d(x, e.r)), mul(e.r, d(x, e.l)))
	case Pow:
		f, g := e.l, e.r
		return mul(pow(f, g), add(mul(mul(g, d(x, f)), pow(f, val(-1))), mul(ln(f), d(x, g))))
	default: // Ln
		return mul(d(x, e.l), pow(e.l, val(-1)))
	}
}

func count(e *Expr) int {
	switch e.kind {
	case Val, Var:
		return 1
	case Ln:
		return count(e.l)
	default:
		return count(e.l) + count(e.r)
	}
}

func main() {
	n := common.Arg(10)
	x := &Expr{kind: Var, name: "x"}
	f := pow(x, x)
	for i := 0; i < n; i++ {
		f = d("x", f)
		fmt.Printf("%d count: %d\n", i+1, count(f))
	}
}
