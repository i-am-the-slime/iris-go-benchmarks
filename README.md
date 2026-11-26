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
