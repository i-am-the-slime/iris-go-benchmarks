package main

import (
	"fmt"

	"perceus/common"
)

type Kind uint8

const (
	Add Kind = iota
	Mul
	Val
	Var
)

type Expr struct {
	kind Kind
	n    int
	l, r *Expr
}

func mkExpr(n, v int) *Expr {
	if n == 0 {
		if v == 0 {
			return &Expr{kind: Var, n: 1}
		}
		return &Expr{kind: Val, n: v}
	}
	return &Expr{kind: Add, l: mkExpr(n-1, v+1), r: mkExpr(n-1, max(v-1, 0))}
}

func appendOp(kind Kind, e1, e2 *Expr) *Expr {
	if e1.kind == kind {
		return &Expr{kind: kind, l: e1.l, r: appendOp(kind, e1.r, e2)}
	}
	return &Expr{kind: kind, l: e1, r: e2}
}

func eval(e *Expr) int {
	switch e.kind {
	case Var:
		return 0
	case Val:
		return e.n
	case Add:
		return eval(e.l) + eval(e.r)
	default:
		return eval(e.l) * eval(e.r)
	}
}

func reassoc(e *Expr) *Expr {
	if e.kind == Add || e.kind == Mul {
		return appendOp(e.kind, reassoc(e.l), reassoc(e.r))
	}
	return e
}

func apply(kind Kind, a, b int) int {
	if kind == Add {
		return a + b
	}
	return a * b
}

func constFolding(e *Expr) *Expr {
	if e.kind != Add && e.kind != Mul {
		return e
	}
	x1, x2 := constFolding(e.l), constFolding(e.r)
	if x1.kind == Val {
		switch {
		case x2.kind == Val:
			return &Expr{kind: Val, n: apply(e.kind, x1.n, x2.n)}
		case x2.kind == e.kind && x2.l.kind == Val:
			return &Expr{kind: e.kind, l: &Expr{kind: Val, n: apply(e.kind, x1.n, x2.l.n)}, r: x2.r}
		case x2.kind == e.kind && x2.r.kind == Val:
			return &Expr{kind: e.kind, l: &Expr{kind: Val, n: apply(e.kind, x1.n, x2.r.n)}, r: x2.l}
		}
	}
	return &Expr{kind: e.kind, l: x1, r: x2}
}

func main() {
	n := common.Arg(20)
	e := mkExpr(n, 1)
	fmt.Printf("%d & %d\n", eval(e), eval(constFolding(reassoc(e))))
}
