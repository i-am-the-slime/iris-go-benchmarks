package main

func foldSections() {
	numbers := func(n int) []int { return randomInts(51, n, 1000) }
	smallFactors := func(n int) []int32 {
		xs := randomInts(52, n, 3)
		out := make([]int32, n)
		for i, x := range xs {
			out[i] = int32(x + 1)
		}
		return out
	}
	type two struct{ left, right []int }
	type twoF struct{ left, right []float64 }
	smallPairs := func(n int) two { return two{randomInts(53, n, 40), randomInts(54, n, 40)} }
	fractions := func(n int) []float64 { return randomNumbers(55, n) }
	fractionPairs := func(n int) twoF { return twoF{randomNumbers(56, n), randomNumbers(57, n)} }
	sumInts := func(xs []int) int {
		total := 0
		for _, x := range xs {
			total += x
		}
		return total
	}
	maxInt := func(xs []int) int {
		if len(xs) == 0 {
			return -1
		}
		best := xs[0]
		for _, x := range xs[1:] {
			best = max(best, x)
		}
		return best
	}
	minInt := func(xs []int) int {
		if len(xs) == 0 {
			return -1
		}
		best := xs[0]
		for _, x := range xs[1:] {
			best = min(best, x)
		}
		return best
	}
	count := func(p func(int) bool) func([]int) int {
		return func(xs []int) int {
			n := 0
			for _, x := range xs {
				if p(x) {
					n++
				}
			}
			return n
		}
	}

	section("simd.sum-int", 100000, numbers, sumInts, identity)
	section("simd.foldl-plus", 100000, numbers, sumInts, identity)
	section("simd.foldMap-additive", 100000, numbers, sumInts, identity)
	section("simd.product-int", 100000, smallFactors, func(xs []int32) int32 {
		product := int32(1)
		for _, x := range xs {
			product *= x
		}
		return product
	}, func(p int32) int { return int(p) })
	section("simd.maximum-int", 100000, numbers, maxInt, identity)
	section("simd.minimum-int", 100000, numbers, minInt, identity)
	section("simd.foldl-max", 100000, numbers, func(xs []int) int {
		best := 0
		for _, x := range xs {
			best = max(best, x)
		}
		return best
	}, identity)
	_ = count
	section("simd.count-filter", 100000, numbers, func(xs []int) int {
		n := 0
		for _, x := range xs {
			if x > 500 {
				n++
			}
		}
		return n
	}, identity)
	section("simd.count-equal", 100000, numbers, func(xs []int) int {
		n := 0
		for _, x := range xs {
			if x == 7 {
				n++
			}
		}
		return n
	}, identity)
	section("simd.all", 100000, numbers, func(xs []int) bool {
		for _, x := range xs {
			if x >= 1000 {
				return false
			}
		}
		return true
	}, digestBool)
	section("simd.any", 100000, numbers, func(xs []int) bool {
		for _, x := range xs {
			if x > 999 {
				return true
			}
		}
		return false
	}, digestBool)
	section("simd.map-sum", 100000, numbers, func(xs []int) int {
		total := 0
		for _, x := range xs {
			total += x * 2
		}
		return total
	}, identity)
	section("simd.filter-sum", 100000, numbers, func(xs []int) int {
		total := 0
		for _, x := range xs {
			if x%2 == 0 {
				total += x
			}
		}
		return total
	}, identity)
	section("simd.dot-int", 100000, smallPairs, func(t two) int {
		total := 0
		for i := range min(len(t.left), len(t.right)) {
			total += t.left[i] * t.right[i]
		}
		return total
	}, identity)
	section("simd.map-int", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = x * 3
		}
		return out
	}, digestInts)
	section("simd.map-add-arrays", 100000, smallPairs, func(t two) []int {
		out := make([]int, min(len(t.left), len(t.right)))
		for i := range out {
			out[i] = t.left[i] + t.right[i]
		}
		return out
	}, digestInts)
	section("simd.sum-number", 100000, fractions, func(xs []float64) float64 {
		total := 0.0
		for _, x := range xs {
			total += x
		}
		return total
	}, digestNumber)
	section("simd.dot-number", 100000, fractionPairs, func(t twoF) float64 {
		total := 0.0
		for i := range min(len(t.left), len(t.right)) {
			total += t.left[i] * t.right[i]
		}
		return total
	}, digestNumber)
	section("simd.maximum-number", 100000, fractions, func(xs []float64) []float64 {
		if len(xs) == 0 {
			return nil
		}
		best := xs[0]
		for _, x := range xs[1:] {
			best = max(best, x)
		}
		return []float64{best}
	}, digestNumbers)
	section("simd.sum-squares-number", 100000, fractions, func(xs []float64) float64 {
		total := 0.0
		for _, x := range xs {
			total += x * x
		}
		return total
	}, digestNumber)
	section("simd.map-number", 100000, fractions, func(xs []float64) []float64 {
		out := make([]float64, len(xs))
		for i, x := range xs {
			out[i] = x * 2.5
		}
		return out
	}, digestNumbers)
}
