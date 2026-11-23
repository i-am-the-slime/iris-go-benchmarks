package main

import (
	"errors"
	"slices"
)

type shape interface{ area() float64 }
type circle struct{ radius float64 }
type square struct{ side float64 }
type rectangle struct{ width, height float64 }

func (c circle) area() float64    { return 3.0 * c.radius * c.radius }
func (s square) area() float64    { return s.side * s.side }
func (r rectangle) area() float64 { return r.width * r.height }

type meters int

type tree struct {
	left, right *tree
	value       int
}

func (t *tree) insert(value int) *tree {
	if t == nil {
		return &tree{value: value}
	}
	if value < t.value {
		t.left = t.left.insert(value)
	} else if value > t.value {
		t.right = t.right.insert(value)
	}
	return t
}

func (t *tree) sum() int {
	if t == nil {
		return 0
	}
	return (t.left.sum() + t.value + t.right.sum()) % 1000003
}

var errNegative = errors.New("negative")

func effectSections() {
	numbers := func(n int) []int { return randomInts(61, n, 1000) }
	sum := func(xs []int) int {
		total := 0
		for _, x := range xs {
			total += x
		}
		return total
	}
	type maybeInt struct {
		value int
		ok    bool
	}

	section("effect.ref-modify-for_", 100000, numbers, sum, identity)
	section("effect.ref-read-write", 100000, numbers, func(xs []int) int {
		rolling := 0
		for _, x := range xs {
			rolling = (rolling*31 + x) % 1000003
		}
		return rolling
	}, identity)
	section("effect.forE", 100000, identity, func(n int) int {
		total := 0
		for i := range n {
			total = (total + i) % 1000003
		}
		return total
	}, identity)
	section("effect.whileE", 100000, identity, func(n int) int {
		total := 0
		for left := n; left > 0; left-- {
			total = (total + left) % 1000003
		}
		return total
	}, identity)
	section("effect.foreachE", 100000, numbers, sum, identity)
	section("effect.foldM", 100000, numbers, sum, identity)
	section("effect.for-array", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = x * 2
		}
		return out
	}, digestInts)
	section("maybe.traverse", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			if x < 0 {
				return nil
			}
			out[i] = x * 2
		}
		return out
	}, digestInts)
	section("maybe.sequence", 100000, func(n int) []maybeInt {
		xs := numbers(n)
		out := make([]maybeInt, n)
		for i, x := range xs {
			out[i] = maybeInt{x, true}
		}
		return out
	}, func(xs []maybeInt) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			if !x.ok {
				return nil
			}
			out[i] = x.value
		}
		return out
	}, digestInts)
	section("maybe.bind-chain", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, first := range xs {
			second := xs[first]
			out[i] = first + second + xs[second]
		}
		return out
	}, digestInts)
	validate := func(x int) (int, error) {
		if x < 0 {
			return 0, errNegative
		}
		return x + 1, nil
	}
	section("either.traverse", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			v, err := validate(x)
			if err != nil {
				return nil
			}
			out[i] = v
		}
		return out
	}, digestInts)
	section("either.foldM", 100000, numbers, func(xs []int) int {
		total := 0
		for _, x := range xs {
			if x < 0 {
				return -1
			}
			total += x
		}
		return total
	}, identity)
	type summary struct{ count, total, largest int }
	section("record.update-fold", 100000, numbers, func(xs []int) summary {
		var s summary
		for _, x := range xs {
			s.count++
			s.total += x
			s.largest = max(s.largest, x)
		}
		return s
	}, func(s summary) int { return s.count + s.total + s.largest })
	section("record.three-field-loop", 100000, numbers, func(xs []int) int {
		total, largest := 0, 0
		for _, x := range xs {
			total += x
			largest = max(largest, x)
		}
		return total + largest
	}, identity)
	section("record.five-field-loop", 100000, numbers, func(xs []int) int {
		smallest, largest, total, above := 1000, 0, 0, 0
		for _, x := range xs {
			smallest = min(smallest, x)
			largest = max(largest, x)
			total += x
			if x > 500 {
				above++
			}
		}
		return smallest + largest + total + above
	}, identity)
	section("newtype.fold", 100000, numbers, func(xs []int) meters {
		var total meters
		for _, x := range xs {
			total += meters(x)
		}
		return total
	}, func(m meters) int { return int(m) })
	section("adt.shape-area", 100000, func(n int) []shape {
		kinds, sizes := randomInts(63, n, 3), randomNumbers(64, n)
		out := make([]shape, n)
		for i := range out {
			switch kinds[i] {
			case 0:
				out[i] = circle{sizes[i]}
			case 1:
				out[i] = square{sizes[i]}
			default:
				out[i] = rectangle{sizes[i], sizes[i] / 2.0}
			}
		}
		return out
	}, func(shapes []shape) float64 {
		total := 0.0
		for _, s := range shapes {
			total += s.area()
		}
		return total
	}, digestNumber)
	section("list.cons-reverse", 100000, numbers, func(xs []int) []int {
		var out []int
		for _, x := range xs {
			out = append(out, x)
		}
		return out
	}, digestInts)
	section("list.foldl", 100000, numbers, sum, identity)
	section("list.map", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = x * 2
		}
		return out
	}, digestInts)
	section("list.non-tail-sum", 10000, numbers, sum, identity)
	section("tuple.state-fold", 100000, numbers, func(xs []int) [2]int {
		older, newer := 0, 0
		for _, x := range xs {
			older, newer = newer, (older+x)%1000003
		}
		return [2]int{older, newer}
	}, func(p [2]int) int { return p[0] + p[1] })
	section("class.semiring-sum", 100000, numbers, sum, identity)
	section("class.ord-largest", 100000, numbers, func(xs []int) int {
		best := 0
		for _, x := range xs {
			best = max(best, x)
		}
		return best
	}, identity)
	section("closure.adders", 100000, numbers, func(xs []int) []int {
		adders := make([]func(int) int, len(xs))
		for i, offset := range xs {
			adders[i] = func(x int) int { return x + offset }
		}
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = adders[i](x)
		}
		return out
	}, digestInts)
	section("compose.pipeline", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = 1 - (x+3)*2%1000
		}
		return out
	}, digestInts)
	section("tree.insert-fold", 10000, func(n int) []int { return randomInts(62, n, 4*n) }, func(xs []int) int {
		var root *tree
		for _, x := range xs {
			root = root.insert(x)
		}
		return root.sum()
	}, identity)
	_ = slices.Clone[[]int]
}
