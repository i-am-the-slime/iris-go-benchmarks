# iris-go-benchmarks

PureScript programs next to the Go you'd write by hand for them. Iris compiles the PureScript to Go,
and a script times both and tells you how close Iris gets.

| Suite | What's in it |
| --- | --- |
| `perceus` | the Perceus paper's programs: nqueens, red-black trees, deriv, cfold, quicksort |
| `leetcode` | twenty-seven LeetCode problems, written the way you'd write them in PureScript: heaps, BFS, union-find, a trie, an LRU cache, sorting records, DP over arrays and strings, bit tricks |
| `holdout` | twelve programs of a real-world flavour that Iris was never tuned on: a parser and evaluator, Game of Life, a JSON printer, Dijkstra on a grid, a bank ledger, word counts, a stack VM, a sequence diff, a task scheduler, LZ77 and RLE, n-body, sudoku |
| `holdout2` | ten more held-out programs, different in kind: an LFU cache, glob matching, a CSV report, Kruskal with union-find, Huffman coding, a rectangle sweep line, a Brainfuck interpreter, a Markov text generator, matrix-chain ordering, a bank queue simulation |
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

googoo 0.1.18-go.14 against iris-go v0.9.4, on Apple Silicon, 10 runs each. Go÷Iris is Go's time as a
share of Iris's: 100 % is a tie, above it Iris wins.

### perceus

| benchmark | Go | Iris | Go÷Iris |
| --- | ---: | ---: | ---: |
| nqueens | 434.07 ms | 449.53 ms | 97 % |
| rbtree | 2.202 s | 315.40 ms | 698 % |
| rbtreeck | 2.174 s | 1.117 s | 195 % |
| deriv | 713.61 ms | 810.41 ms | 88 % |
| cfold | 284.76 ms | 137.73 ms | 207 % |
| quicksort10k | 2.52 ms | 2.23 ms | 113 % |
| quicksort1M | 100.65 ms | 50.71 ms | 198 % |

### leetcode

| benchmark | Go | Iris | Go÷Iris |
| --- | ---: | ---: | ---: |
| trapping-rain-water | 243.46 ms | 270.68 ms | 90 % |
| group-anagrams | 339.29 ms | 442.65 ms | 77 % |
| longest-substring | 313.98 ms | 205.84 ms | 153 % |
| meeting-rooms-ii | 396.29 ms | 390.14 ms | 102 % |
| largest-rectangle | 275.44 ms | 332.31 ms | 83 % |
| edit-distance | 238.76 ms | 285.64 ms | 84 % |
| number-of-islands | 231.48 ms | 216.38 ms | 107 % |
| median-stream | 226.82 ms | 106.16 ms | 214 % |
| median-two-sorted | 241.51 ms | 320.76 ms | 75 % |
| counting-bits | 223.40 ms | 151.49 ms | 147 % |
| longest-subarray-limit | 241.52 ms | 254.61 ms | 95 % |
| cat-and-mouse | 596.24 ms | 287.99 ms | 207 % |
| minimum-height-trees | 246.03 ms | 323.84 ms | 76 % |
| longer-segments | 362.58 ms | 266.76 ms | 136 % |
| count-substrings-one-diff | 305.37 ms | 493.76 ms | 62 % |
| network-delay-time | 164.37 ms | 533.80 ms | 31 % |
| network-delay-time-gomap | 163.40 ms | 238.21 ms | 69 % |
| network-delay-time-indexed | 162.66 ms | 124.90 ms | 130 % |
| word-ladder | 258.66 ms | 288.88 ms | 90 % |
| connected-components | 139.17 ms | 112.68 ms | 124 % |
| prefix-scores | 141.11 ms | 313.75 ms | 45 % |
| prefix-scores-array | 141.25 ms | 215.47 ms | 66 % |
| prefix-scores-vect | 143.64 ms | 193.74 ms | 74 % |
| prefix-scores-record | 142.40 ms | 716.09 ms | 20 % |
| sliding-window-maximum | 315.89 ms | 289.05 ms | 109 % |
| longest-increasing-subsequence | 739.43 ms | 679.67 ms | 109 % |
| coin-change | 193.96 ms | 142.10 ms | 136 % |
| lru-cache | 85.45 ms | 91.45 ms | 93 % |
| lru-cache-st | 84.64 ms | 70.91 ms | 119 % |
| top-k-frequent-words | 173.52 ms | 202.30 ms | 86 % |
| merge-intervals | 829.07 ms | 750.34 ms | 110 % |
| wildcard-matching | 312.73 ms | 320.38 ms | 98 % |
| total-hamming-distance | 138.38 ms | 140.19 ms | 99 % |

`lru-cache-st`, `network-delay-time-gomap` and `network-delay-time-indexed` are the same problems
as the ones above them, written the way the Go twin is: with a `Go.Map` and arrays.

`prefix-scores-array`, `prefix-scores-vect` and `prefix-scores-record` are the same trie with each node's
children in an array of 26 slots, a `Vect 26` and a record of one field per letter. The Go twin
indexes a `[26]*node`. `prefix-scores` keeps them in a `Map Char`; against a Go twin that uses a
`map[byte]*node` instead of the array, Iris comes out ahead.

### holdout

| benchmark | Go | Iris | Go÷Iris |
| --- | ---: | ---: | ---: |
| expression-evaluator | 168.53 ms | 376.55 ms | 45 % |
| game-of-life | 246.59 ms | 249.14 ms | 99 % |
| json-printer | 173.95 ms | 255.80 ms | 68 % |
| grid-dijkstra | 149.87 ms | 296.11 ms | 51 % |
| ledger | 101.14 ms | 3.456 s | 3 % |
| word-frequency | 210.24 ms | 215.28 ms | 98 % |
| stack-machine | 171.88 ms | 1.619 s | 11 % |
| sequence-diff | 154.24 ms | 127.61 ms | 121 % |
| task-scheduler | 101.77 ms | 569.17 ms | 18 % |
| compression | 141.20 ms | 170.04 ms | 83 % |
| n-body | 174.17 ms | 252.28 ms | 69 % |
| sudoku | 252.46 ms | 507.12 ms | 50 % |

Twelve programs written for this suite without looking at the compiler. Profiling them found several
of the fixes in go.14, so they are no longer held out; `holdout2` is the next set that is. Where the
two sides differ in more than style:

- `n-body`: the Go twin updates each pair once for both bodies, the PureScript works every pair out
  from both sides, so it does twice the force calculations. With the same algorithm they tie.
- `sudoku`: the Go twin finds candidates with a bitmap and solves by filling in and undoing one
  grid; the PureScript takes the difference of candidate arrays and copies the grid per guess.
- `grid-dijkstra`, `task-scheduler`: the Go twins use `container/heap`, the PureScript a `Set`.
- `ledger`, `word-frequency`: Go counts in a hash map, the PureScript in a `Map String`.

### holdout2

| benchmark | Go | Iris | Go÷Iris |
| --- | ---: | ---: | ---: |
| lfu-cache | 162.41 ms | 238.20 ms | 68 % |
| glob-matcher | 171.76 ms | 294.64 ms | 58 % |
| csv-report | 119.45 ms | 138.88 ms | 86 % |
| union-find | 110.84 ms | 58.27 ms | 190 % |
| huffman | 142.56 ms | 162.12 ms | 88 % |
| rectangle-sweep | 103.34 ms | 710.20 ms | 15 % |
| brainfuck | 146.19 ms | 2.162 s | 7 % |
| markov-text | 128.15 ms | 264.65 ms | 48 % |
| matrix-chain | 192.09 ms | 742.75 ms | 26 % |
| bank-queue | 149.54 ms | 732.87 ms | 20 % |

Ten more programs written without looking at the compiler, measured once, `--runs 5`, with the
same googoo. Nothing has been tuned on these yet. `lfu-cache`, `huffman` and `bank-queue` keep
their queue in a `Map` or `Set` where the Go twins use `container/heap`, and `rectangle-sweep` keeps
the crossed rectangles in a `Set` where Go uses a sorted slice.

### sweep

398 rows, every section at n and 10 n. The median is 100 %, 323 are at or above 90 % and 3 are below 50 %.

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
