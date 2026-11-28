// A Brainfuck interpreter running a generated program of nested counting loops. The source is
// compiled first: runs of `+ - < >` fold into one instruction each, and every bracket learns
// where its partner is.
package main

import (
	"fmt"
	"strings"

	"holdout2/random"
)

type opcode int

const (
	add opcode = iota
	move
	output
	openLoop
	closeLoop
)

type instruction struct {
	op  opcode
	arg int
}

func compile(source string) []instruction {
	var program []instruction
	var open []int
	for i := 0; i < len(source); {
		c := source[i]
		run := 1
		for i+run < len(source) && source[i+run] == c {
			run++
		}
		i += run
		switch c {
		case '+':
			program = append(program, instruction{add, run})
		case '-':
			program = append(program, instruction{add, -run})
		case '>':
			program = append(program, instruction{move, run})
		case '<':
			program = append(program, instruction{move, -run})
		case '.':
			for range run {
				program = append(program, instruction{output, 0})
			}
		case '[':
			for range run {
				open = append(open, len(program))
				program = append(program, instruction{openLoop, 0})
			}
		case ']':
			for range run {
				opening := open[len(open)-1]
				open = open[:len(open)-1]
				program[opening].arg = len(program)
				program = append(program, instruction{closeLoop, opening})
			}
		}
	}
	return program
}

type machine struct{ executed, outputs, checksum int }

// run runs on a tape of 30000 byte cells until the program counter runs off the end.
func run(program []instruction) machine {
	var m machine
	tape := make([]byte, 30000)
	pointer := 0
	for counter := 0; counter < len(program); counter++ {
		m.executed++
		in := program[counter]
		switch in.op {
		case add:
			tape[pointer] += byte(in.arg)
		case move:
			pointer += in.arg
		case output:
			m.outputs++
			m.checksum = random.ChecksumStep(m.checksum, int(tape[pointer]))
		case openLoop:
			if tape[pointer] == 0 {
				counter = in.arg
			}
		case closeLoop:
			if tape[pointer] != 0 {
				counter = in.arg
			}
		}
	}
	return m
}

// loopAt writes a loop that counts its cell down from 2 to 9. Its body works on the three cells
// to the right and may hold loops of its own on the fourth, so every loop ends and leaves its
// counter at 0.
func loopAt(b *strings.Builder, depth int, s *random.Stream) {
	times := s.Below(8) + 2
	b.WriteString(strings.Repeat("+", times))
	b.WriteString("[>")
	loopBody(b, depth, s)
	b.WriteString("<-]")
}

// loopBody writes two to five steps, each touching a cell one to three to the right of the
// counter, or nesting a loop four to the right. It starts and ends one to the right.
func loopBody(b *strings.Builder, depth int, s *random.Stream) {
	steps := s.Below(4) + 2
	offset := 1
	for range steps {
		kinds := 3
		if depth > 0 {
			kinds = 4
		}
		switch kind := s.Below(kinds); kind {
		case 3:
			moveBetween(b, offset, 4)
			offset = 4
			loopAt(b, depth-1, s)
		case 2:
			target := s.Below(3) + 1
			moveBetween(b, offset, target)
			offset = target
			b.WriteByte('.')
		default:
			target := s.Below(3) + 1
			amount := s.Below(4) + 1
			moveBetween(b, offset, target)
			offset = target
			if kind == 0 {
				b.WriteString(strings.Repeat("+", amount))
			} else {
				b.WriteString(strings.Repeat("-", amount))
			}
		}
	}
	moveBetween(b, offset, 1)
}

func moveBetween(b *strings.Builder, from, to int) {
	if to >= from {
		b.WriteString(strings.Repeat(">", to-from))
	} else {
		b.WriteString(strings.Repeat("<", from-to))
	}
}

func main() {
	blockCount := random.Size(25000)
	s := random.NewStream(4242)
	var b strings.Builder
	for range blockCount {
		loopAt(&b, 3, s)
	}
	source := b.String()
	program := compile(source)
	m := run(program)
	fmt.Printf("program %d characters, %d instructions\n", len(source), len(program))
	fmt.Printf("executed %d, outputs %d, output checksum %d\n", m.executed, m.outputs, m.checksum)
}
