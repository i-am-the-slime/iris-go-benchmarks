// A small stack machine: bytecode with local variables and jumps, interpreted one instruction at
// a time, running a program that adds up the lengths of the Collatz sequences of 1 to n.
package main

import (
	"fmt"

	"holdout/random"
)

type opcode int

const (
	push opcode = iota
	load
	store
	add
	multiply
	divide
	modulo
	lessThan
	equal
	jump
	jumpIfZero
	halt
)

type instruction struct {
	op  opcode
	arg int
}

type machine struct {
	counter  int
	stack    []int
	locals   [8]int
	executed int
}

func (m *machine) pop() int {
	v := m.stack[len(m.stack)-1]
	m.stack = m.stack[:len(m.stack)-1]
	return v
}

func (m *machine) push(v int) { m.stack = append(m.stack, v) }

func run(program []instruction) *machine {
	m := &machine{}
	for m.counter < len(program) {
		in := program[m.counter]
		if in.op == halt {
			break
		}
		m.counter++
		m.executed++
		switch in.op {
		case push:
			m.push(in.arg)
		case load:
			m.push(m.locals[in.arg])
		case store:
			m.locals[in.arg] = m.pop()
		case add, multiply, divide, modulo, lessThan, equal:
			b, a := m.pop(), m.pop()
			m.push(arithmetic(in.op, a, b))
		case jump:
			m.counter = in.arg
		case jumpIfZero:
			if m.pop() == 0 {
				m.counter = in.arg
			}
		}
	}
	return m
}

func arithmetic(op opcode, a, b int) int {
	switch op {
	case add:
		return a + b
	case multiply:
		return a * b
	case divide:
		return a / b
	case modulo:
		return a % b
	case lessThan:
		if a < b {
			return 1
		}
		return 0
	default:
		if a == b {
			return 1
		}
		return 0
	}
}

// Locals: 0 is n, 1 the sequence's current number, 2 its steps so far, 3 the running total.
func collatzSteps(limit int) []instruction {
	return []instruction{
		{push, 1}, {store, 0}, //                                              0: n = 1
		{push, 0}, {store, 3}, //                                              2: total = 0
		{load, 0}, {push, limit}, {lessThan, 0}, {jumpIfZero, 46}, //          4: while n < limit
		{load, 0}, {store, 1}, //                                              8:   x = n
		{push, 0}, {store, 2}, //                                             10:   steps = 0
		{load, 1}, {push, 1}, {equal, 0}, {jumpIfZero, 17}, //                12:   while x != 1
		{jump, 37},
		{load, 1}, {push, 2}, {modulo, 0}, {jumpIfZero, 28}, //               17:     if x is odd
		{load, 1}, {push, 3}, {multiply, 0}, {push, 1}, {add, 0}, {store, 1}, // 21:     x = 3x + 1
		{jump, 32},
		{load, 1}, {push, 2}, {divide, 0}, {store, 1}, //                     28:     else x = x / 2
		{load, 2}, {push, 1}, {add, 0}, {store, 2}, //                        32:     steps++
		{jump, 12},
		{load, 3}, {load, 2}, {add, 0}, {store, 3}, //                        37:   total += steps
		{load, 0}, {push, 1}, {add, 0}, {store, 0}, //                        41:   n++
		{jump, 4},
		{halt, 0}, //                                                         46
	}
}

func main() {
	limit := random.Size(50000)
	fmt.Printf("collatz steps below 10: %d\n", run(collatzSteps(10)).locals[3])
	m := run(collatzSteps(limit))
	fmt.Printf("collatz steps below %d: %d\n", limit, m.locals[3])
	fmt.Println("instructions executed", m.executed)
}
