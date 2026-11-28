# iris-go-benchmarks

PureScript programs next to the Go you'd write by hand for them. Iris compiles the PureScript to Go,
and a script times both and tells you how close Iris gets.

| Suite | What's in it |
| --- | --- |
| `perceus` | the Perceus paper's programs: nqueens, red-black trees, deriv, cfold, quicksort |
| `leetcode` | twenty-seven LeetCode problems, written the way you'd write them in PureScript: heaps, BFS, union-find, a trie, an LRU cache, sorting records, DP over arrays and strings, bit tricks |
| `holdout` | twelve programs of a real-world flavour that Iris was never tuned on: a parser and evaluator, Game of Life, a JSON printer, Dijkstra on a grid, a bank ledger, word counts, a stack VM, a sequence diff, a task scheduler, LZ77 and RLE, n-body, sudoku |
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

googoo 0.1.18-go.13 built from main (d199e446) against the released iris-go runtime, on Apple Silicon,
10 runs each. Go÷Iris is Go's time as a share of Iris's: 100 % is a tie, above it Iris wins.

### perceus

| benchmark | Go | Iris | Go÷Iris |
| --- | ---: | ---: | ---: |
| nqueens | 473.17 ms | 488.60 ms | 97 % |
| rbtree | 2.554 s | 334.64 ms | 763 % |
| rbtreeck | 2.452 s | 1.150 s | 213 % |
| deriv | 731.20 ms | 807.98 ms | 90 % |
| cfold | 296.04 ms | 138.79 ms | 213 % |
| quicksort10k | 2.81 ms | 2.60 ms | 108 % |
| quicksort1M | 101.93 ms | 49.94 ms | 204 % |

### leetcode

| benchmark | Go | Iris | Go÷Iris |
| --- | ---: | ---: | ---: |
| trapping-rain-water | 244.80 ms | 270.52 ms | 90 % |
| group-anagrams | 352.54 ms | 469.40 ms | 75 % |
| longest-substring | 316.26 ms | 206.07 ms | 153 % |
| meeting-rooms-ii | 398.81 ms | 395.42 ms | 101 % |
| largest-rectangle | 281.19 ms | 329.18 ms | 85 % |
| edit-distance | 240.13 ms | 292.12 ms | 82 % |
| number-of-islands | 235.32 ms | 224.39 ms | 105 % |
| median-stream | 227.80 ms | 111.06 ms | 205 % |
| median-two-sorted | 275.11 ms | 361.83 ms | 76 % |
| counting-bits | 224.05 ms | 211.47 ms | 106 % |
| longest-subarray-limit | 248.39 ms | 256.66 ms | 97 % |
| cat-and-mouse | 604.49 ms | 509.55 ms | 119 % |
| minimum-height-trees | 256.34 ms | 350.50 ms | 73 % |
| longer-segments | 378.70 ms | 265.17 ms | 143 % |
| count-substrings-one-diff | 307.42 ms | 501.30 ms | 61 % |
| network-delay-time | 167.69 ms | 554.10 ms | 30 % |
| network-delay-time-gomap | 167.27 ms | 253.05 ms | 66 % |
| network-delay-time-indexed | 168.09 ms | 134.73 ms | 125 % |
| word-ladder | 262.58 ms | 290.41 ms | 90 % |
| connected-components | 146.89 ms | 117.68 ms | 125 % |
| prefix-scores | 151.09 ms | 328.50 ms | 46 % |
| prefix-scores-array | 149.29 ms | 227.63 ms | 66 % |
| prefix-scores-vect | 165.07 ms | 208.69 ms | 79 % |
| prefix-scores-record | 150.02 ms | 730.16 ms | 21 % |
| sliding-window-maximum | 313.41 ms | 298.63 ms | 105 % |
| longest-increasing-subsequence | 758.82 ms | 689.88 ms | 110 % |
| coin-change | 192.13 ms | 141.81 ms | 135 % |
| lru-cache | 85.12 ms | 91.37 ms | 93 % |
| lru-cache-st | 85.11 ms | 71.18 ms | 120 % |
| top-k-frequent-words | 172.35 ms | 200.66 ms | 86 % |
| merge-intervals | 816.75 ms | 734.07 ms | 111 % |
| wildcard-matching | 304.29 ms | 319.44 ms | 95 % |
| total-hamming-distance | 135.34 ms | 139.83 ms | 97 % |

`lru-cache-st`, `network-delay-time-gomap` and `network-delay-time-indexed` are the same problems
as the ones above them, written the way the Go twin is: with a `Go.Map` and arrays.

`prefix-scores-array`, `prefix-scores-vect` and `prefix-scores-record` are the same trie with each node's
children in an array of 26 slots, a `Vect 26` and a record of one field per letter. The Go twin
indexes a `[26]*node`. `prefix-scores` keeps them in a `Map Char`; against a Go twin that uses a
`map[byte]*node` instead of the array, Iris comes out ahead. The `prefix-scores-vect` row is from googoo
built from main 0afe3005, the first build that holds a `Vect 26` inline as Go's `[26]*node`.

### sweep

398 rows, every section at n and 10 n. The median is 99.5 %, 296 are at or above 90 % and 3 are below 50 %.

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
