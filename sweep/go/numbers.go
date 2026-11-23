package main

import (
	"math"
	"math/bits"
)

func mapInts(f func(int) int) func([]int) []int {
	return func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = f(x)
		}
		return out
	}
}

func numberSections() {
	numbers := func(n int) []int { return randomInts(41, n, 1000) }
	signedNumbers := func(n int) []int {
		xs := randomInts(42, n, 2001)
		for i := range xs {
			xs[i] -= 1000
		}
		return xs
	}
	fractions := func(n int) []float64 { return randomNumbers(43, n) }
	type two struct{ left, right []int }

	section("int.toNumber-floor", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = int(math.Floor(float64(x) * 1.37))
		}
		return out
	}, digestInts)
	section("int.round-ceil", 100000, fractions, func(xs []float64) []int {
		out := make([]int, len(xs))
		for i, f := range xs {
			out[i] = int(math.Round(f/3.0)) + int(math.Ceil(f))
		}
		return out
	}, digestInts)
	section("int.div-mod", 100000, signedNumbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			q, m := x/7, x%7
			if m < 0 {
				q, m = q-1, m+7
			}
			out[i] = q + m
		}
		return out
	}, digestInts)
	section("int.quot-rem", 100000, signedNumbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = x/7 + x%7
		}
		return out
	}, digestInts)
	section("int.xorshift-iterate", 100000, identity, func(n int) int {
		x := uint32(1)
		for range n {
			x ^= x << 13
			x ^= x >> 17
			x ^= x << 5
		}
		return int(x >> 1)
	}, identity)
	section("int.popcount", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = bits.OnesCount(uint(x))
		}
		return out
	}, digestInts)
	section("int.gcd", 100000, func(n int) two {
		l, r := randomInts(44, n, 100000), randomInts(45, n, 100000)
		for i := range l {
			l[i]++
			r[i]++
		}
		return two{l, r}
	}, func(t two) []int {
		out := make([]int, len(t.left))
		for i := range out {
			a, b := t.left[i], t.right[i]
			for b != 0 {
				a, b = b, a%b
			}
			out[i] = a
		}
		return out
	}, digestInts)
	section("int.collatz-steps", 10000, identity, func(limit int) int {
		total := 0
		for start := 1; start <= limit; start++ {
			for x := start; x != 1; total++ {
				if x%2 == 0 {
					x /= 2
				} else {
					x = 3*x + 1
				}
			}
		}
		return total
	}, identity)
	section("int.fibonacci-mod", 100000, identity, func(n int) int {
		a, b := 0, 1
		for range n {
			a, b = b, (a+b)%1000003
		}
		return a
	}, identity)
	section("number.sqrt", 100000, fractions, func(xs []float64) []float64 {
		out := make([]float64, len(xs))
		for i, x := range xs {
			out[i] = math.Sqrt(x)
		}
		return out
	}, digestNumbers)
	section("number.arith", 100000, fractions, func(xs []float64) []float64 {
		out := make([]float64, len(xs))
		for i, x := range xs {
			out[i] = x*1.5 + x/3.0 - 2.0
		}
		return out
	}, digestNumbers)
	section("int.min-max-clamp", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = min(max(x, 200), 800)
		}
		return out
	}, digestInts)
}
