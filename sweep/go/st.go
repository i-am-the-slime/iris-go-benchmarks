package main

import (
	"cmp"
	"slices"
)

func stSections() {
	numbers := func(n int) []int { return randomInts(11, n, 1000) }

	section("st.push", 100000, numbers, func(xs []int) []int {
		var out []int
		for _, x := range xs {
			out = append(out, x*2)
		}
		return out
	}, digestInts)
	section("st.pop-drain", 100000, numbers, func(xs []int) int {
		stack := slices.Clone(xs)
		total := 0
		for len(stack) > 0 {
			total += stack[len(stack)-1]
			stack = stack[:len(stack)-1]
		}
		return total
	}, identity)
	section("st.shift-queue", 100000, numbers, func(xs []int) int {
		queue := slices.Clone(xs)
		total := 0
		for len(queue) > 0 {
			front := queue[0]
			queue = queue[1:]
			total = (total*3 + front) % 1000003
		}
		return total
	}, identity)
	section("st.push-shift-queue", 100000, numbers, func(xs []int) int {
		queue := slices.Clone(xs)
		total := 0
		for len(queue) > 0 {
			front := queue[0]
			queue = queue[1:]
			if front < 500 {
				queue = append(queue, front+500)
			}
			total = (total + front) % 1000003
		}
		return total
	}, identity)
	section("st.unshift", 2000, numbers, func(xs []int) []int {
		var out []int
		for _, x := range xs {
			out = slices.Insert(out, 0, x)
		}
		return out
	}, digestInts)
	section("st.peek-poke-pass", 100000, numbers, func(xs []int) []int {
		cells := slices.Clone(xs)
		for i := 0; i+1 < len(cells); i++ {
			if cells[i] > cells[i+1] {
				cells[i], cells[i+1] = cells[i+1], cells[i]
			}
		}
		return cells
	}, digestInts)
	section("st.modify-all", 100000, numbers, func(xs []int) []int {
		cells := slices.Clone(xs)
		for i := range cells {
			cells[i] *= 2
		}
		return cells
	}, digestInts)
	section("st.splice-middle", 2000, numbers, func(xs []int) []int {
		var out []int
		for _, x := range xs {
			out = slices.Insert(out, len(out)/2, x)
		}
		return out
	}, digestInts)
	section("st.thaw-freeze", 100000, numbers, func(xs []int) []int {
		cells := slices.Clone(xs)
		cells[0] = 1
		return slices.Clone(cells)
	}, digestInts)
	section("st.sortBy", 100000, numbers, func(xs []int) []int {
		out := slices.Clone(xs)
		slices.SortFunc(out, func(a, b int) int { return cmp.Compare(b, a) })
		return out
	}, digestInts)
	section("st.sort", 100000, numbers, func(xs []int) []int {
		out := slices.Clone(xs)
		slices.Sort(out)
		return out
	}, digestInts)
	section("st.for-poke", 100000, identity, func(n int) []int {
		cells := make([]int, n)
		for i := range cells {
			cells[i] = i % 1000 * 3
		}
		return cells
	}, digestInts)
	section("st.foreach-push", 100000, numbers, func(xs []int) []int {
		var evens []int
		for _, x := range xs {
			if x%2 == 0 {
				evens = append(evens, x)
			}
		}
		return evens
	}, digestInts)
	section("st.while-countdown", 100000, identity, func(n int) int {
		total := 0
		for left := n; left > 0; left-- {
			total = (total + left) % 1000003
		}
		return total
	}, identity)
	section("stref.modify-loop", 100000, numbers, func(xs []int) int {
		total := 0
		for _, x := range xs {
			total += x
		}
		return total
	}, identity)
	section("indexed.next-walk", 100000, numbers, func(xs []int) int {
		total := 0
		for _, x := range xs {
			total += x
		}
		return total
	}, identity)
	section("indexed.prev-walk", 100000, numbers, func(xs []int) int {
		total := 0
		for i := len(xs) - 1; i >= 0; i-- {
			total = (total*3 + xs[i]) % 1000003
		}
		return total
	}, identity)
	section("indexed.forWithIndex", 100000, numbers, func(xs []int) []int {
		var sums []int
		running := 0
		for _, x := range xs {
			running += x
			sums = append(sums, running)
		}
		return sums
	}, digestInts)
	section("indexed.st-prefix-sums", 100000, numbers, func(xs []int) []int {
		cells := slices.Clone(xs)
		for i := 1; i < len(cells); i++ {
			cells[i] += cells[i-1]
		}
		return cells
	}, digestInts)
	section("indexed.st-swap-reverse", 100000, numbers, func(xs []int) []int {
		cells := slices.Clone(xs)
		for l, r := 0, len(cells)-1; l < r; l, r = l+1, r-1 {
			cells[l], cells[r] = cells[r], cells[l]
		}
		return cells
	}, digestInts)
}
