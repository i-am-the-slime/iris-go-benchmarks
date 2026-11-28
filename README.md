# iris-go-benchmarks

PureScript programs next to the Go you'd write by hand for them. Iris compiles the PureScript to Go,
and a script times both and tells you how close Iris gets.

| Suite | What's in it |
| --- | --- |
| `perceus` | the Perceus paper's programs: nqueens, red-black trees, deriv, cfold, quicksort |
| `leetcode` | twenty-seven LeetCode problems, written the way you'd write them in PureScript: heaps, BFS, union-find, a trie, an LRU cache, sorting records, DP over arrays and strings, bit tricks |
| `sweep` | one program that times about a hundred small sections (arrays, maps, strings, ST, folds, effects) at n and 10 n |

Each suite has `src` (PureScript), `go` (the hand-written Go) and a `spago.yaml`.

## Running

You need Iris with the Go backend, Go 1.27, [hyperfine](https://github.com/sharkdp/hyperfine) and
[spago-script-go](https://github.com/i-am-the-slime/spago-script/tree/main/go) (as `gogogo`).

```sh
gogogo scripts/bench.purs perceus
gogogo scripts/bench.purs leetcode --runs 11 edit-distance counting-bits
gogogo scripts/bench.purs all --save-baseline
```

```
== perceus
| benchmark | Go | Iris | Go÷Iris | baseline | output | peak RSS Go / Iris | load |
|---|---|---|---|---|---|---|---|
| nqueens | 462.14 ms | 477.05 ms | 97 % | new | same | 127 / 165 MiB | 5,01 7,75 9,31 |
| deriv | 711.64 ms | 819.55 ms | 87 % | new | same | 1253 / 1208 MiB | 5,09 7,72 9,29 |
```

Go÷Iris is Go's time as a share of Iris's: above 100 % Iris is faster. Names after the suite pick
benchmarks (for the sweep, any section containing the name). `--runs` defaults to 7.

`--save-baseline` keeps the scores in `baselines/<suite>.json`. Later runs say `REGRESSED` when a
score falls more than 10 % below it, `improved` when it rises more than that. A regression, or a
program printing something else than its Go twin, makes the script exit with 1.

`IRIS` picks the iris binary, `IRIS_GO` a local iris-go checkout to build against. The Go that
Iris writes ends up in `gen/`, the programs in `bin/`, if you want to profile them.

## Latest numbers

googoo 0.1.18-go.13 against the released iris-go runtime, on Apple Silicon. Go÷Iris is Go's time
as a share of Iris's: 100 % is a tie, above it Iris wins.

### perceus

| benchmark | Go | Iris | Go÷Iris |
| --- | ---: | ---: | ---: |
| nqueens | 447.59 ms | 456.71 ms | 98 % |
| rbtree | 2.234 s | 317.68 ms | 703 % |
| rbtreeck | 2.458 s | 1.300 s | 189 % |
| deriv | 693.01 ms | 772.47 ms | 90 % |
| cfold | 304.21 ms | 159.77 ms | 190 % |
| quicksort10k | 2.94 ms | 2.46 ms | 119 % |
| quicksort1M | 98.46 ms | 47.89 ms | 206 % |

### leetcode

| benchmark | Go | Iris | Go÷Iris |
| --- | ---: | ---: | ---: |
| trapping-rain-water | 238.90 ms | 261.17 ms | 91 % |
| group-anagrams | 306.66 ms | 402.75 ms | 76 % |
| longest-substring | 308.43 ms | 201.17 ms | 153 % |
| meeting-rooms-ii | 717.75 ms | 554.02 ms | 130 % |
| largest-rectangle | 279.75 ms | 312.22 ms | 90 % |
| edit-distance | 234.20 ms | 316.92 ms | 74 % |
| number-of-islands | 237.96 ms | 228.40 ms | 104 % |
| median-stream | 223.49 ms | 104.46 ms | 214 % |
| median-two-sorted | 241.32 ms | 316.95 ms | 76 % |
| counting-bits | 240.42 ms | 218.63 ms | 110 % |
| longest-subarray-limit | 249.68 ms | 263.07 ms | 95 % |
| cat-and-mouse | 659.73 ms | 490.98 ms | 134 % |
| minimum-height-trees | 226.49 ms | 295.37 ms | 77 % |
| longer-segments | 380.17 ms | 256.38 ms | 148 % |
| count-substrings-one-diff | 296.17 ms | 482.35 ms | 61 % |
| network-delay-time | 190.39 ms | 558.66 ms | 34 % |
| network-delay-time-gomap | 211.94 ms | 281.34 ms | 75 % |
| network-delay-time-indexed | 167.60 ms | 125.25 ms | 134 % |
| word-ladder | 253.53 ms | 285.43 ms | 89 % |
| connected-components | 137.68 ms | 117.26 ms | 117 % |
| prefix-scores | 134.52 ms | 498.09 ms | 27 % |
| sliding-window-maximum | 299.67 ms | 294.70 ms | 102 % |
| longest-increasing-subsequence | 712.43 ms | 669.66 ms | 106 % |
| coin-change | 188.06 ms | 156.01 ms | 121 % |
| lru-cache | 82.04 ms | 88.17 ms | 93 % |
| lru-cache-st | 81.62 ms | 69.41 ms | 118 % |
| top-k-frequent-words | 168.03 ms | 148.41 ms | 113 % |
| merge-intervals | 792.06 ms | 720.30 ms | 110 % |
| wildcard-matching | 300.85 ms | 315.35 ms | 95 % |
| total-hamming-distance | 132.14 ms | 133.56 ms | 99 % |

`lru-cache-st`, `network-delay-time-gomap` and `network-delay-time-indexed` are the same problems
as the ones above them, written the way the Go twin is: with a `Go.Map` and arrays.

### sweep

398 rows, every section at n and 10 n. The median is 96 %, 234 are at or above 90 % and 71 are below 50 %.

`simd.dot-number` and `simd.sum-squares-number` print different last digits from Go because Go
fuses the multiply-adds (FMA), so don't worry about their `DIFFERS`.

A few sections lose for reasons that aren't the compiler's code:

- `map.delete-int` and `set.delete-int`: the Go twin deletes straight out of its input, like you
  would with a map you're done with. Iris copies the map first, because the harness hands the work
  to a foreign `measure` as a closure, and Iris can't know that closure only runs once. In a normal
  program the map would be deleted from in place.
- `array.insert-sorted`: `Array.insert` finds the spot with a linear scan, the Go twin uses
  `slices.BinarySearch`. Both still shift the tail over, so it's the same O(n²), just a slower
  scan. `Data.Array` has no binary-search insert to use instead.
