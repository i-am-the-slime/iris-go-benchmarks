package main

import (
	"maps"
	"slices"
)

func mapSections() {
	keys := func(n int) []int { return randomInts(21, n, 4*n) }
	queries := func(n int) []int { return randomInts(22, n, 4*n) }
	words := func(n int) []string { return randomWords(23, n) }
	intMap := func(n int) map[int]int {
		ks := keys(n)
		m := make(map[int]int, len(ks))
		for _, k := range ks {
			m[k] = k
		}
		return m
	}
	intSet := func(n int) map[int]struct{} {
		ks := keys(n)
		s := make(map[int]struct{}, len(ks))
		for _, k := range ks {
			s[k] = struct{}{}
		}
		return s
	}
	setOf := func(xs []int) map[int]struct{} {
		s := make(map[int]struct{}, len(xs))
		for _, k := range xs {
			s[k] = struct{}{}
		}
		return s
	}
	stringSetOf := func(xs []string) map[string]struct{} {
		s := make(map[string]struct{}, len(xs))
		for _, k := range xs {
			s[k] = struct{}{}
		}
		return s
	}
	wordCounts := func(xs []string) map[string]int {
		m := make(map[string]int)
		for _, w := range xs {
			m[w]++
		}
		return m
	}
	type mapQueries struct {
		table   map[int]int
		queries []int
	}
	type setQueries struct {
		set     map[int]struct{}
		queries []int
	}
	type stringMapQueries struct {
		table   map[string]int
		queries []string
	}
	type stringSetQueries struct {
		set     map[string]struct{}
		queries []string
	}
	type twoMaps struct{ left, right map[int]int }
	type twoSets struct{ left, right map[int]struct{} }

	section("map.insert-int", 10000, keys, func(ks []int) map[int]int {
		m := make(map[int]int, len(ks))
		for _, k := range ks {
			m[k] = k
		}
		return m
	}, digestIntMap)
	section("map.lookup-int", 10000, func(n int) mapQueries { return mapQueries{intMap(n), queries(n)} }, func(in mapQueries) int {
		total := 0
		for _, q := range in.queries {
			if v, ok := in.table[q]; ok {
				total = (total + v) % 1000003
			}
		}
		return total
	}, identity)
	section("map.member-int", 10000, func(n int) mapQueries { return mapQueries{intMap(n), queries(n)} }, func(in mapQueries) int {
		count := 0
		for _, q := range in.queries {
			if _, ok := in.table[q]; ok {
				count++
			}
		}
		return count
	}, identity)
	section("map.delete-int", 10000, func(n int) mapQueries { return mapQueries{intMap(n), keys(n)} }, func(in mapQueries) map[int]int {
		for _, k := range in.queries[:len(in.queries)/2] {
			delete(in.table, k)
		}
		return in.table
	}, digestIntMap)
	counting := func(ks []int) map[int]int {
		counts := map[int]int{}
		for _, k := range ks {
			counts[k%1000]++
		}
		return counts
	}
	section("map.alter-int", 10000, keys, counting, digestIntMap)
	section("map.insertWith-int", 10000, keys, counting, digestIntMap)
	section("map.fromFoldable-int", 10000, keys, func(ks []int) map[int]int {
		m := make(map[int]int, len(ks))
		for _, k := range ks {
			m[k] = k
		}
		return m
	}, digestIntMap)
	section("map.toUnfoldable-int", 10000, intMap, func(m map[int]int) []pair {
		ks := slices.Sorted(maps.Keys(m))
		out := make([]pair, len(ks))
		for i, k := range ks {
			out[i] = pair{k, m[k]}
		}
		return out
	}, digestPairs)
	section("map.foldl", 10000, intMap, func(m map[int]int) int {
		total := 0
		for _, v := range m {
			total = (total + v) % 1000003
		}
		return total
	}, identity)
	twoIntMaps := func(n int) twoMaps {
		right := map[int]int{}
		for _, q := range queries(n) {
			right[q] = 1
		}
		return twoMaps{intMap(n), right}
	}
	section("map.union", 10000, twoIntMaps, func(in twoMaps) map[int]int {
		for k, v := range in.right {
			if _, ok := in.left[k]; !ok {
				in.left[k] = v
			}
		}
		return in.left
	}, digestIntMap)
	section("map.unionWith", 10000, twoIntMaps, func(in twoMaps) map[int]int {
		for k, v := range in.right {
			in.left[k] += v
		}
		return in.left
	}, digestIntMap)
	section("map.filter", 10000, intMap, func(m map[int]int) map[int]int {
		maps.DeleteFunc(m, func(_ int, v int) bool { return v%2 != 0 })
		return m
	}, digestIntMap)
	section("map.keys-values", 10000, intMap, func(m map[int]int) [2][]int {
		ks := slices.Sorted(maps.Keys(m))
		vs := make([]int, len(ks))
		for i, k := range ks {
			vs[i] = m[k]
		}
		return [2][]int{ks, vs}
	}, func(r [2][]int) int { return digestInts(r[0]) + digestInts(r[1]) })
	section("map.size-per-insert", 10000, keys, func(ks []int) []int {
		set := map[int]struct{}{}
		var sizes []int
		for _, k := range ks {
			set[k] = struct{}{}
			if k%100 == 0 {
				sizes = append(sizes, len(set))
			}
		}
		return sizes
	}, digestInts)
	section("map.insert-tuple-key", 10000, keys, func(ks []int) map[[2]int]int {
		m := make(map[[2]int]int, len(ks))
		for _, k := range ks {
			m[[2]int{k % 300, k / 300}] = k
		}
		return m
	}, func(m map[[2]int]int) int {
		total := 0
		for _, v := range m {
			total = (total + v) % 1000003
		}
		return checksumStep(len(m), total)
	})
	section("map.insert-string", 10000, words, func(ws []string) map[string]int {
		m := make(map[string]int, len(ws))
		for _, w := range ws {
			m[w] = 1
		}
		return m
	}, digestStringMap)
	section("map.lookup-string", 10000, func(n int) stringMapQueries {
		m := map[string]int{}
		for _, w := range words(n) {
			m[w] = 1
		}
		return stringMapQueries{m, randomWords(24, n)}
	}, func(in stringMapQueries) int {
		total := 0
		for _, q := range in.queries {
			if v, ok := in.table[q]; ok {
				total = (total + v) % 1000003
			}
		}
		return total
	}, identity)
	section("map.insertWith-string", 10000, words, wordCounts, digestStringMap)
	section("map.fromFoldable-string", 10000, words, func(ws []string) map[string]int {
		m := make(map[string]int, len(ws))
		for _, w := range ws {
			m[w] = 1
		}
		return m
	}, digestStringMap)
	section("set.insert-int", 10000, keys, func(ks []int) map[int]struct{} {
		s := make(map[int]struct{}, len(ks))
		for _, k := range ks {
			s[k] = struct{}{}
		}
		return s
	}, digestIntSet)
	section("set.member-int", 10000, func(n int) setQueries { return setQueries{intSet(n), queries(n)} }, func(in setQueries) int {
		count := 0
		for _, q := range in.queries {
			if _, ok := in.set[q]; ok {
				count++
			}
		}
		return count
	}, identity)
	section("set.delete-int", 10000, func(n int) setQueries { return setQueries{intSet(n), queries(n)} }, func(in setQueries) map[int]struct{} {
		for _, q := range in.queries {
			delete(in.set, q)
		}
		return in.set
	}, digestIntSet)
	section("set.fromFoldable-int", 10000, keys, setOf, digestIntSet)
	section("set.toUnfoldable-int", 10000, intSet, func(s map[int]struct{}) []int { return slices.Sorted(maps.Keys(s)) }, digestInts)
	section("set.union", 10000, func(n int) twoSets { return twoSets{intSet(n), setOf(queries(n))} }, func(in twoSets) map[int]struct{} {
		for k := range in.right {
			in.left[k] = struct{}{}
		}
		return in.left
	}, digestIntSet)
	section("set.filter", 10000, intSet, func(s map[int]struct{}) map[int]struct{} {
		maps.DeleteFunc(s, func(k int, _ struct{}) bool { return k%2 != 0 })
		return s
	}, digestIntSet)
	section("set.insert-string", 10000, words, func(ws []string) map[string]struct{} {
		s := make(map[string]struct{}, len(ws))
		for _, w := range ws {
			s[w] = struct{}{}
		}
		return s
	}, digestStringSet)
	section("set.member-string", 10000, func(n int) stringSetQueries {
		return stringSetQueries{stringSetOf(words(n)), randomWords(24, n)}
	}, func(in stringSetQueries) int {
		count := 0
		for _, q := range in.queries {
			if _, ok := in.set[q]; ok {
				count++
			}
		}
		return count
	}, identity)
	section("set.fromFoldable-string", 10000, words, stringSetOf, digestStringSet)
	section("object.insert", 2000, words, func(ws []string) map[string]int {
		m := make(map[string]int, len(ws))
		for _, w := range ws {
			m[w] = 1
		}
		return m
	}, digestStringMap)
	section("object.lookup", 10000, func(n int) stringMapQueries {
		return stringMapQueries{wordCounts(words(n)), randomWords(24, n)}
	}, func(in stringMapQueries) int {
		total := 0
		for _, q := range in.queries {
			if v, ok := in.table[q]; ok {
				total += v
			}
		}
		return total
	}, identity)
	section("object.fromFoldableWith", 10000, words, wordCounts, digestStringMap)
	section("object.fromFoldable", 10000, words, func(ws []string) map[string]int {
		m := make(map[string]int, len(ws))
		for _, w := range ws {
			m[w] = 1
		}
		return m
	}, digestStringMap)
	section("object.foldl", 10000, func(n int) map[string]int { return wordCounts(words(n)) }, func(m map[string]int) int {
		total := 0
		for _, v := range m {
			total += v
		}
		return total
	}, identity)
	section("object.keys", 10000, func(n int) map[string]int { return wordCounts(words(n)) }, func(m map[string]int) []string {
		return slices.Sorted(maps.Keys(m))
	}, digestStrings)
}
