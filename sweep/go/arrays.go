package main

import (
	"cmp"
	"slices"
	"strconv"
	"strings"
)

type keyed struct{ key, group, value int }

type listNode struct {
	head int
	tail *listNode
}

func arraySections() {
	numbers := func(n int) []int { return randomInts(1, n, 1000) }
	sortedNumbers := func(n int) []int { xs := numbers(n); slices.Sort(xs); return xs }
	type withPositions struct{ values, positions []int }
	numbersWithPositions := func(n int) withPositions { return withPositions{numbers(n), randomInts(2, n, n)} }
	type two struct{ left, right []int }
	twoNumberArrays := func(n int) two { return two{numbers(n), randomInts(9, n, 1000)} }
	chunksOfTen := func(n int) [][]int {
		out := make([][]int, n/10)
		for c := range out {
			chunk := make([]int, 10)
			for i := range chunk {
				chunk[i] = c*10 + i
			}
			out[c] = chunk
		}
		return out
	}
	keyedRecords := func(n int) []keyed {
		xs := numbers(n)
		out := make([]keyed, n)
		for i, x := range xs {
			out[i] = keyed{key: x, group: x % 10, value: i}
		}
		return out
	}
	recordValues := func(xs []keyed) int {
		c := 0
		for _, r := range xs {
			c = checksumStep(c, r.value)
		}
		return c
	}
	digestTwo := func(t two) int { return digestInts(t.left) + digestInts(t.right) }

	section("array.cons-build", 2000, numbers, func(xs []int) []int {
		var out []int
		for _, x := range xs {
			out = slices.Insert(out, 0, x)
		}
		return out
	}, digestInts)
	section("array.snoc-build", 2000, numbers, func(xs []int) []int {
		var out []int
		for _, x := range xs {
			out = append(out, x)
		}
		return out
	}, digestInts)
	section("array.uncons-walk", 2000, numbers, func(xs []int) int {
		total := 0
		for len(xs) > 0 {
			total += xs[0]
			xs = xs[1:]
		}
		return total
	}, identity)
	section("array.unsnoc-stack", 2000, numbers, func(xs []int) int {
		total := 0
		for len(xs) > 0 {
			total += xs[len(xs)-1]
			xs = xs[:len(xs)-1]
		}
		return total
	}, identity)
	section("array.head-tail-walk", 2000, numbers, func(xs []int) int {
		total := 0
		for len(xs) > 0 {
			total += xs[0]
			xs = xs[1:]
		}
		return total
	}, identity)
	section("array.last-init-walk", 2000, numbers, func(xs []int) int {
		total := 0
		for len(xs) > 0 {
			total += xs[len(xs)-1]
			xs = xs[:len(xs)-1]
		}
		return total
	}, identity)
	section("array.index-random", 100000, numbersWithPositions, func(in withPositions) int {
		total := 0
		for _, p := range in.positions {
			total += in.values[p]
		}
		return total
	}, identity)
	section("array.updateAt-loop", 2000, numbersWithPositions, func(in withPositions) []int {
		out := slices.Clone(in.values)
		for _, p := range in.positions {
			out[p] = p * 3
		}
		return out
	}, digestInts)
	section("array.modifyAt-loop", 2000, numbersWithPositions, func(in withPositions) []int {
		out := slices.Clone(in.values)
		for _, p := range in.positions {
			out[p]++
		}
		return out
	}, digestInts)
	section("array.insertAt-loop", 2000, numbers, func(xs []int) []int {
		var out []int
		for _, x := range xs {
			out = slices.Insert(out, x%(len(out)+1), x)
		}
		return out
	}, digestInts)
	section("array.deleteAt-loop", 2000, numbers, func(xs []int) []int {
		out := slices.Clone(xs)
		for _, x := range xs[:len(xs)/2] {
			at := x % len(out)
			out = slices.Delete(out, at, at+1)
		}
		return out
	}, digestInts)
	section("array.insert-sorted", 2000, numbers, func(xs []int) []int {
		var out []int
		for _, x := range xs {
			at, _ := slices.BinarySearch(out, x)
			out = slices.Insert(out, at, x)
		}
		return out
	}, digestInts)
	section("array.filter", 100000, numbers, func(xs []int) []int {
		var out []int
		for _, x := range xs {
			if x%2 == 0 {
				out = append(out, x)
			}
		}
		return out
	}, digestInts)
	section("array.partition", 100000, numbers, func(xs []int) two {
		var yes, no []int
		for _, x := range xs {
			if x < 500 {
				yes = append(yes, x)
			} else {
				no = append(no, x)
			}
		}
		return two{yes, no}
	}, digestTwo)
	section("array.map", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = x*3 + 1
		}
		return out
	}, digestInts)
	section("array.mapWithIndex", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = i + x
		}
		return out
	}, digestInts)
	section("array.concatMap", 100000, numbers, func(xs []int) []int {
		out := make([]int, 0, 2*len(xs))
		for _, x := range xs {
			out = append(out, x, x+1)
		}
		return out
	}, digestInts)
	section("array.concat", 100000, chunksOfTen, func(chunks [][]int) []int { return slices.Concat(chunks...) }, digestInts)
	section("array.zipWith", 100000, twoNumberArrays, func(t two) []int {
		out := make([]int, min(len(t.left), len(t.right)))
		for i := range out {
			out[i] = t.left[i] + t.right[i]
		}
		return out
	}, digestInts)
	section("array.zip-unzip", 100000, twoNumberArrays, func(t two) two {
		pairs := make([]pair, min(len(t.left), len(t.right)))
		for i := range pairs {
			pairs[i] = pair{t.left[i], t.right[i]}
		}
		left, right := make([]int, len(pairs)), make([]int, len(pairs))
		for i, p := range pairs {
			left[i], right[i] = p.first, p.second
		}
		return two{left, right}
	}, digestTwo)
	section("array.foldr", 100000, numbers, func(xs []int) int {
		total := 0
		for i := len(xs) - 1; i >= 0; i-- {
			total = (total*7 + xs[i]) % 1000003
		}
		return total
	}, identity)
	section("array.foldlWithIndex", 100000, numbers, func(xs []int) int {
		total := 0
		for i, x := range xs {
			total = (total + i*x) % 1000003
		}
		return total
	}, identity)
	section("array.scanl", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		total := 0
		for i, x := range xs {
			total += x
			out[i] = total
		}
		return out
	}, digestInts)
	section("array.reverse", 100000, numbers, func(xs []int) []int {
		out := slices.Clone(xs)
		slices.Reverse(out)
		return out
	}, digestInts)
	section("array.sort-int", 100000, numbers, func(xs []int) []int {
		out := slices.Clone(xs)
		slices.Sort(out)
		return out
	}, digestInts)
	section("array.sortBy-descending", 100000, numbers, func(xs []int) []int {
		out := slices.Clone(xs)
		slices.SortFunc(out, func(a, b int) int { return cmp.Compare(b, a) })
		return out
	}, digestInts)
	section("array.sortWith-record", 100000, keyedRecords, func(xs []keyed) []keyed {
		out := slices.Clone(xs)
		slices.SortStableFunc(out, func(a, b keyed) int { return cmp.Compare(a.key, b.key) })
		return out
	}, recordValues)
	section("array.sortBy-two-keys", 100000, keyedRecords, func(xs []keyed) []keyed {
		out := slices.Clone(xs)
		slices.SortStableFunc(out, func(a, b keyed) int {
			return cmp.Or(cmp.Compare(a.group, b.group), cmp.Compare(a.key, b.key))
		})
		return out
	}, recordValues)
	section("array.sort-number", 100000, func(n int) []float64 { return randomNumbers(3, n) }, func(xs []float64) []float64 {
		out := slices.Clone(xs)
		slices.Sort(out)
		return out
	}, digestNumbers)
	section("array.sort-string", 100000, func(n int) []string { return randomWords(4, n) }, func(xs []string) []string {
		out := slices.Clone(xs)
		slices.Sort(out)
		return out
	}, digestStrings)
	section("array.nub", 100000, numbers, func(xs []int) []int {
		seen := map[int]bool{}
		var out []int
		for _, x := range xs {
			if !seen[x] {
				seen[x] = true
				out = append(out, x)
			}
		}
		return out
	}, digestInts)
	section("array.nubBy", 100000, numbers, func(xs []int) []int {
		return nubByKey(xs, func(x int) int { return x % 100 })
	}, digestInts)
	runLengths := func(xs []int, same func(a, b int) bool) []int {
		var out []int
		for i := 0; i < len(xs); {
			j := i + 1
			for j < len(xs) && same(xs[i], xs[j]) {
				j++
			}
			out = append(out, j-i)
			i = j
		}
		return out
	}
	_ = runLengths
	section("array.group", 100000, sortedNumbers, func(xs []int) []int {
		var out []int
		for i := 0; i < len(xs); {
			j := i + 1
			for j < len(xs) && xs[i] == xs[j] {
				j++
			}
			out = append(out, j-i)
			i = j
		}
		return out
	}, digestInts)
	section("array.groupBy", 100000, sortedNumbers, func(xs []int) []int {
		var out []int
		for i := 0; i < len(xs); {
			j := i + 1
			for j < len(xs) && xs[i]/10 == xs[j]/10 {
				j++
			}
			out = append(out, j-i)
			i = j
		}
		return out
	}, digestInts)
	section("array.slice-windows", 100000, numbers, func(xs []int) int {
		total := 0
		for w := 0; w < len(xs)/16; w++ {
			for _, x := range xs[w*16 : w*16+16] {
				total += x
			}
		}
		return total
	}, identity)
	section("array.take-drop", 100000, numbers, func(xs []int) two {
		half := len(xs) / 2
		return two{xs[:half], xs[half:]}
	}, digestTwo)
	spanBelow := func(xs []int) two {
		i := 0
		for i < len(xs) && xs[i] < 500 {
			i++
		}
		return two{xs[:i], xs[i:]}
	}
	section("array.span", 100000, sortedNumbers, spanBelow, digestTwo)
	section("array.takeWhile-dropWhile", 100000, sortedNumbers, spanBelow, digestTwo)
	section("array.find", 100000, numbers, func(xs []int) []int {
		out := make([]int, 0, 20)
		for target := 1000; target <= 1019; target++ {
			found := 0
			for _, x := range xs {
				if x == target {
					found = x
					break
				}
			}
			out = append(out, found)
		}
		return out
	}, digestInts)
	section("array.findIndex", 100000, numbers, func(xs []int) []int {
		out := make([]int, 0, 20)
		for target := 1000; target <= 1019; target++ {
			out = append(out, slices.Index(xs, target))
		}
		return out
	}, digestInts)
	section("array.elem", 100000, numbers, func(xs []int) int {
		count := 0
		for target := 1000; target <= 1019; target++ {
			if slices.Contains(xs, target) {
				count++
			}
		}
		return count
	}, identity)
	section("array.range", 100000, identity, func(n int) []int {
		out := make([]int, n+1)
		for i := range out {
			out[i] = i
		}
		return out
	}, digestInts)
	section("array.replicate", 100000, identity, func(n int) []int {
		out := make([]int, n)
		for i := range out {
			out[i] = 7
		}
		return out
	}, digestInts)
	section("array.mapMaybe", 100000, numbers, func(xs []int) []int {
		var out []int
		for _, x := range xs {
			if x%2 == 0 {
				out = append(out, x/2)
			}
		}
		return out
	}, digestInts)
	section("array.joinWith-show", 100000, numbers, func(xs []int) string {
		parts := make([]string, len(xs))
		for i, x := range xs {
			parts[i] = strconv.Itoa(x)
		}
		return strings.Join(parts, ",")
	}, digestString)
	section("array.intercalate", 2000, func(n int) []string { return randomWords(5, n) }, func(words []string) string {
		return strings.Join(words, ", ")
	}, digestString)
	toList := func(xs []int) *listNode {
		var list *listNode
		for i := len(xs) - 1; i >= 0; i-- {
			list = &listNode{xs[i], list}
		}
		return list
	}
	section("array.fromFoldable-list", 100000, func(n int) *listNode { return toList(numbers(n)) }, func(list *listNode) []int {
		var out []int
		for node := list; node != nil; node = node.tail {
			out = append(out, node.head)
		}
		return out
	}, digestInts)
	section("array.toUnfoldable-list", 100000, numbers, toList, func(list *listNode) int {
		c := 0
		for node := list; node != nil; node = node.tail {
			c = checksumStep(c, node.head)
		}
		return c
	})
	section("array.head-last-index", 100000, numbers, func(xs []int) []int {
		out := make([]int, len(xs))
		for i, x := range xs {
			out[i] = xs[0] + xs[len(xs)-1] + x
		}
		return out
	}, digestInts)
	section("array.length-nested", 100000, chunksOfTen, func(chunks [][]int) int {
		total := 0
		for _, chunk := range chunks {
			total += len(chunk)
		}
		return total
	}, identity)
	section("array.zip-pairs", 100000, twoNumberArrays, func(t two) []pair {
		pairs := make([]pair, min(len(t.left), len(t.right)))
		for i := range pairs {
			pairs[i] = pair{t.left[i], t.right[i]}
		}
		return pairs
	}, digestPairs)
	section("array.number-map", 100000, func(n int) []float64 { return randomNumbers(6, n) }, func(xs []float64) []float64 {
		out := make([]float64, len(xs))
		for i, x := range xs {
			out[i] = x * 1.5
		}
		return out
	}, digestNumbers)
	section("array.all-any", 100000, numbers, func(xs []int) [2]bool {
		every, some := true, false
		for _, x := range xs {
			if x < 0 {
				every = false
				break
			}
		}
		for _, x := range xs {
			if x > 999 {
				some = true
				break
			}
		}
		return [2]bool{every, some}
	}, func(r [2]bool) int { return digestBool(r[0]) + digestBool(r[1]) })
	section("array.findLast", 100000, numbers, func(xs []int) int {
		for i := len(xs) - 1; i >= 0; i-- {
			if xs[i] == 0 {
				return i
			}
		}
		return -1
	}, identity)
}

// nubByKey keeps the first element of each key when all it may do with keys is
// order them, as `nubBy (comparing key)` does: sort the positions by key, keep
// the first of each run of equal keys, and put the survivors back in order.
func nubByKey[T any, K cmp.Ordered](xs []T, key func(T) K) []T {
	type keyed struct {
		key      K
		position int
	}
	sorted := make([]keyed, len(xs))
	for i, x := range xs {
		sorted[i] = keyed{key(x), i}
	}
	slices.SortFunc(sorted, func(a, b keyed) int {
		return cmp.Or(cmp.Compare(a.key, b.key), cmp.Compare(a.position, b.position))
	})
	var firsts []int
	for i, k := range sorted {
		if i == 0 || sorted[i-1].key != k.key {
			firsts = append(firsts, k.position)
		}
	}
	slices.Sort(firsts)
	out := make([]T, len(firsts))
	for i, p := range firsts {
		out[i] = xs[p]
	}
	return out
}
