#!/usr/bin/env gogogo
-- | Builds each benchmark twice, from the PureScript with Iris and from the hand-written Go, runs
-- | both, and prints Go's time as a share of Iris's: above 100 % Iris is faster. Each score is
-- | judged against baselines/<suite>.json, and a regression or a program whose output differs
-- | from its Go twin makes the script exit with 1.
-- |
-- |   gogogo scripts/bench.purs <perceus|leetcode|holdout|holdout2|holdout3|holdout4|sweep|all> [--runs N] [--save-baseline] [name...]
-- |   gogogo scripts/bench.purs <services|services-cli|services-servers> [--runs N] [--seconds S] [name...]
-- |
-- | The services suites (not in `all`) are the CLIs and servers of services/: the CLIs timed with
-- | hyperfine on generated inputs, the servers loaded with oha (HTTP) or services/go/drive
-- | (Connect) for S seconds, Go and Iris in turns, and scored by requests per second.
-- |
-- | `IRIS` names the iris binary, `IRIS_GO` a local iris-go checkout to build against. `SERVICES_DIR`
-- | builds the services from another copy of services/, say one with local library overrides.
module Bench where

import Script.Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (either)
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (fromMaybe, isJust)
import Data.Number as Number
import Data.String (Pattern(..))
import Data.String as String
import Data.Traversable (for)
import Data.Tuple.Nested ((/\))
import Foreign.Object as Object
import Script.Baseline (Verdict(..), judge, readBaseline, verdictLabel, writeBaseline)
import Script.Environment (envOr, setEnv, setEnvUnlessSet)
import Script.Files (changeDirectory, scriptDirectory)
import Script.Hyperfine (defaultBenchmark, hyperfine)
import Script.Statistics (median, percentOf)
import Script.Table (markdownTable)
import Script.Text (decimals, linesOf, substitute)

main :: Effect Unit
main = run do
  here <- scriptDirectory
  changeDirectory (here / "..")
  options <- parseOptions <$> (args # liftEffect)
  useTheBenchmarkToolchain
  verdicts <- for (suitesFor options.suite) (benchmarkSuite options)
  when (Array.any not verdicts) (exit 1 # liftEffect)

------------------------------------------------------------------------------------------------
-- Options

type Options = { suite :: String, runs :: Int, seconds :: Int, saveBaseline :: Boolean, only :: Array String }

parseOptions :: Array String -> Options
parseOptions given = case Array.uncons given of
  Just { head: suite, tail } -> readFlags { suite, runs: 7, seconds: 10, saveBaseline: false, only: [] } tail
  Nothing -> { suite: "all", runs: 7, seconds: 10, saveBaseline: false, only: [] }
  where
  readFlags options flags = case Array.uncons flags of
    Nothing -> options
    Just { head: "--runs", tail } -> readFlags options { runs = fromMaybe options.runs (Int.fromString =<< Array.head tail) } (Array.drop 1 tail)
    Just { head: "--seconds", tail } -> readFlags options { seconds = fromMaybe options.seconds (Int.fromString =<< Array.head tail) } (Array.drop 1 tail)
    Just { head: "--save-baseline", tail } -> readFlags options { saveBaseline = true } tail
    Just { head: name, tail } -> readFlags options { only = Array.snoc options.only name } tail

suitesFor :: String -> Array Suite
suitesFor = case _ of
  "all" -> [ perceus, leetcode, holdout, holdout2, holdout3, holdout4, sweep ]
  "services" -> [ servicesCli, servicesServers ]
  name -> Array.filter (\suite -> suite.name == name) [ perceus, leetcode, holdout, holdout2, holdout3, holdout4, sweep, servicesCli, servicesServers ]

-- | Go 1.27 with SIMD, as the Go that Iris writes wants it.
useTheBenchmarkToolchain :: forall r. Om r () Unit
useTheBenchmarkToolchain = do
  _ <- setEnvUnlessSet "GOTOOLCHAIN" "go1.27.4"
  _ <- setEnvUnlessSet "GOEXPERIMENT" "simd"
  benchRuntime <- envOr "BENCH_IRIS_GO" ""
  when (benchRuntime /= "") (setEnv "IRIS_GO" benchRuntime)
  runtime <- envOr "IRIS_GO" "the published iris-go"
  log ("iris-go: " <> runtime)

------------------------------------------------------------------------------------------------
-- Suites

-- | One row of a suite's table: the times of both sides for one benchmark, and what else is
-- | worth seeing next to them.
type Row =
  { name :: String
  , goSeconds :: Number
  , irisSeconds :: Number
  , sameOutput :: Boolean
  , details :: Array String
  }

type Suite =
  { name :: String
  , detailHeaders :: Array String
  , measure :: forall r. Options -> Om r () (Array Row)
  }

-- | Measures a suite, prints its table, and says whether everything held up.
benchmarkSuite :: forall r. Options -> Suite -> Om r () Boolean
benchmarkSuite options suite = do
  log ("== " <> suite.name)
  rows <- suite.measure options
  baseline <- readBaseline baselineFile
  let judged = rows <#> \row -> { row, verdict: judge 0.1 baseline row.name (goShare row) }
  log (markdownTable headers (tableRow <$> judged))
  when options.saveBaseline do
    writeBaseline baselineFile (Object.union (Object.fromFoldable ((\row -> row.name /\ goShare row) <$> rows)) baseline)
    log ("saved " <> baselineFile)
  pure (Array.all (\{ row, verdict } -> row.sameOutput && verdict /= Regressed) judged)
  where
  baselineFile = "baselines" / (suite.name <> ".json")
  headers = [ "benchmark", "Go", "Iris", "Go÷Iris", "baseline", "output" ] <> suite.detailHeaders
  tableRow { row, verdict } =
    [ row.name, seconds row.goSeconds, seconds row.irisSeconds, decimals 0 (goShare row) <> " %", verdictLabel verdict, if row.sameOutput then "same" else "DIFFERS" ]
      <> row.details

-- | Go's time as a share of Iris's: above 100 % Iris is faster.
goShare :: Row -> Number
goShare row = percentOf row.goSeconds row.irisSeconds

------------------------------------------------------------------------------------------------
-- A program per benchmark: Perceus and LeetCode

-- | A benchmark with a program of its own on each side: the PureScript module whose main it
-- | runs, the Go package next to it, and the argument both get.
type ProgramCase = { name :: String, module :: String, goPackage :: String, argument :: String }

perceus :: Suite
perceus = programSuite "perceus" "Bench"
  [ { name: "nqueens", module: "NQueens", goPackage: "nqueens", argument: "13" }
  , { name: "rbtree", module: "RBTree", goPackage: "rbtree", argument: "4200000" }
  , { name: "rbtreeck", module: "RBTreeCk", goPackage: "rbtreeck", argument: "4200000" }
  , { name: "deriv", module: "Deriv", goPackage: "deriv", argument: "10" }
  , { name: "cfold", module: "CFold", goPackage: "cfold", argument: "20" }
  , { name: "quicksort10k", module: "Quicksort", goPackage: "quicksort", argument: "1" }
  , { name: "quicksort1M", module: "Quicksort", goPackage: "quicksort", argument: "1000000" }
  ]

leetcode :: Suite
leetcode = programSuite "leetcode" "LC"
  [ { name: "trapping-rain-water", module: "TrappingRainWater", goPackage: "trapping-rain-water", argument: "1000" }
  , { name: "group-anagrams", module: "GroupAnagrams", goPackage: "group-anagrams", argument: "1500000" }
  , { name: "longest-substring", module: "LongestSubstring", goPackage: "longest-substring", argument: "100" }
  , { name: "meeting-rooms-ii", module: "MeetingRooms", goPackage: "meeting-rooms-ii", argument: "20" }
  , { name: "largest-rectangle", module: "LargestRectangle", goPackage: "largest-rectangle", argument: "400" }
  , { name: "edit-distance", module: "EditDistance", goPackage: "edit-distance", argument: "45" }
  , { name: "number-of-islands", module: "NumberOfIslands", goPackage: "number-of-islands", argument: "10" }
  , { name: "median-stream", module: "MedianStream", goPackage: "median-stream", argument: "1000000" }
  , { name: "median-two-sorted", module: "MedianTwoSorted", goPackage: "median-two-sorted", argument: "4000000" }
  , { name: "counting-bits", module: "CountingBits", goPackage: "counting-bits", argument: "340" }
  , { name: "longest-subarray-limit", module: "LongestCalmSubarray", goPackage: "longest-subarray-limit", argument: "20" }
  , { name: "cat-and-mouse", module: "CatAndMouse", goPackage: "cat-and-mouse", argument: "1500" }
  , { name: "minimum-height-trees", module: "MinimumHeightTrees", goPackage: "minimum-height-trees", argument: "8" }
  , { name: "longer-segments", module: "LongerSegments", goPackage: "longer-segments", argument: "1000" }
  , { name: "count-substrings-one-diff", module: "OneLetterDifferences", goPackage: "count-substrings-one-diff", argument: "160" }
  , { name: "network-delay-time", module: "NetworkDelayTime", goPackage: "network-delay-time", argument: "4" }
  , { name: "network-delay-time-gomap", module: "NetworkDelayTimeGoMap", goPackage: "network-delay-time", argument: "4" }
  , { name: "network-delay-time-indexed", module: "NetworkDelayTimeIndexed", goPackage: "network-delay-time", argument: "4" }
  , { name: "word-ladder", module: "WordLadder", goPackage: "word-ladder", argument: "60" }
  , { name: "connected-components", module: "ConnectedComponents", goPackage: "connected-components", argument: "10" }
  , { name: "prefix-scores", module: "PrefixScores", goPackage: "prefix-scores", argument: "3" }
  , { name: "prefix-scores-array", module: "PrefixScoresArray", goPackage: "prefix-scores", argument: "3" }
  , { name: "prefix-scores-vect", module: "PrefixScoresVect", goPackage: "prefix-scores", argument: "3" }
  , { name: "prefix-scores-record", module: "PrefixScoresRecord", goPackage: "prefix-scores", argument: "3" }
  , { name: "sliding-window-maximum", module: "SlidingWindowMaximum", goPackage: "sliding-window-maximum", argument: "30" }
  , { name: "longest-increasing-subsequence", module: "LongestIncreasingSubsequence", goPackage: "longest-increasing-subsequence", argument: "10" }
  , { name: "coin-change", module: "CoinChange", goPackage: "coin-change", argument: "200" }
  , { name: "lru-cache", module: "LruCache", goPackage: "lru-cache", argument: "2000000" }
  , { name: "lru-cache-st", module: "LruCacheST", goPackage: "lru-cache", argument: "2000000" }
  , { name: "top-k-frequent-words", module: "TopKFrequentWords", goPackage: "top-k-frequent-words", argument: "10" }
  , { name: "merge-intervals", module: "MergeIntervals", goPackage: "merge-intervals", argument: "10" }
  , { name: "wildcard-matching", module: "WildcardMatching", goPackage: "wildcard-matching", argument: "24" }
  , { name: "total-hamming-distance", module: "TotalHammingDistance", goPackage: "total-hamming-distance", argument: "300" }
  ]

-- | Programs of a real-world flavour that the compiler was never tuned on.
holdout :: Suite
holdout = programSuite "holdout" "Holdout"
  [ { name: "expression-evaluator", module: "ExpressionEvaluator", goPackage: "expression-evaluator", argument: "200000" }
  , { name: "game-of-life", module: "GameOfLife", goPackage: "game-of-life", argument: "300" }
  , { name: "json-printer", module: "JsonPrinter", goPackage: "json-printer", argument: "20000" }
  , { name: "grid-dijkstra", module: "GridDijkstra", goPackage: "grid-dijkstra", argument: "40" }
  , { name: "ledger", module: "Ledger", goPackage: "ledger", argument: "4000000" }
  , { name: "ledger-hashmap", module: "LedgerHashMap", goPackage: "ledger", argument: "4000000" }
  , { name: "word-frequency", module: "WordFrequency", goPackage: "word-frequency", argument: "300000" }
  , { name: "stack-machine", module: "StackMachine", goPackage: "stack-machine", argument: "50000" }
  , { name: "sequence-diff", module: "SequenceDiff", goPackage: "sequence-diff", argument: "30" }
  , { name: "task-scheduler", module: "TaskScheduler", goPackage: "task-scheduler", argument: "200000" }
  , { name: "compression", module: "Compression", goPackage: "compression", argument: "20000" }
  , { name: "n-body", module: "NBody", goPackage: "n-body", argument: "6000000" }
  , { name: "sudoku", module: "Sudoku", goPackage: "sudoku", argument: "2000" }
  ]

-- | Ten more programs the compiler was never tuned on, unlike the first ones in kind.
holdout2 :: Suite
holdout2 = programSuite "holdout2" "Holdout2"
  [ { name: "lfu-cache", module: "LfuCache", goPackage: "lfu-cache", argument: "600000" }
  , { name: "glob-matcher", module: "GlobMatcher", goPackage: "glob-matcher", argument: "300000" }
  , { name: "csv-report", module: "CsvReport", goPackage: "csv-report", argument: "400000" }
  , { name: "union-find", module: "UnionFind", goPackage: "union-find", argument: "300000" }
  , { name: "huffman", module: "Huffman", goPackage: "huffman", argument: "3000000" }
  , { name: "rectangle-sweep", module: "RectangleSweep", goPackage: "rectangle-sweep", argument: "80000" }
  , { name: "brainfuck", module: "Brainfuck", goPackage: "brainfuck", argument: "25000" }
  , { name: "markov-text", module: "MarkovText", goPackage: "markov-text", argument: "450000" }
  , { name: "matrix-chain", module: "MatrixChain", goPackage: "matrix-chain", argument: "900" }
  , { name: "bank-queue", module: "BankQueue", goPackage: "bank-queue", argument: "1500000" }
  ]

-- | Fourteen programs written blind, without looking at the compiler or its output.
holdout3 :: Suite
holdout3 = programSuite "holdout3" "Holdout3"
  [ { name: "calculator", module: "Calculator", goPackage: "calculator", argument: "40000" }
  , { name: "config-validation", module: "ConfigValidation", goPackage: "config-validation", argument: "500000" }
  , { name: "todo-reducer", module: "TodoReducer", goPackage: "todo-reducer", argument: "800000" }
  , { name: "dependency-resolver", module: "DependencyResolver", goPackage: "dependency-resolver", argument: "200000" }
  , { name: "image-filter", module: "ImageFilter", goPackage: "image-filter", argument: "2600" }
  , { name: "kmeans", module: "KMeans", goPackage: "kmeans", argument: "500000" }
  , { name: "bloom-filter", module: "BloomFilter", goPackage: "bloom-filter", argument: "800000" }
  , { name: "text-justify", module: "TextJustify", goPackage: "text-justify", argument: "30000" }
  , { name: "order-book", module: "OrderBook", goPackage: "order-book", argument: "3000000" }
  , { name: "regex-derivatives", module: "RegexDerivatives", goPackage: "regex-derivatives", argument: "20000" }
  , { name: "pricing-rules", module: "PricingRules", goPackage: "pricing-rules", argument: "1000000" }
  , { name: "encoding-round-trip", module: "EncodingRoundTrip", goPackage: "encoding-round-trip", argument: "120000" }
  , { name: "connect-four", module: "ConnectFour", goPackage: "connect-four", argument: "6" }
  , { name: "calendar-scheduler", module: "CalendarScheduler", goPackage: "calendar-scheduler", argument: "400000" }
  ]

-- | Fourteen more programs written blind, in everyday application shapes, for a one-time measurement.
holdout4 :: Suite
holdout4 = programSuite "holdout4" "Holdout4"
  [ { name: "shopping-cart", module: "ShoppingCart", goPackage: "shopping-cart", argument: "4500000" }
  , { name: "log-aggregator", module: "LogAggregator", goPackage: "log-aggregator", argument: "700000" }
  , { name: "markdown-render", module: "MarkdownRender", goPackage: "markdown-render", argument: "250000" }
  , { name: "route-planner", module: "RoutePlanner", goPackage: "route-planner", argument: "260000" }
  , { name: "spreadsheet", module: "Spreadsheet", goPackage: "spreadsheet", argument: "8000" }
  , { name: "chess-moves", module: "ChessMoves", goPackage: "chess-moves", argument: "16000" }
  , { name: "bank-ledger", module: "BankLedger", goPackage: "bank-ledger", argument: "4000000" }
  , { name: "ttl-cache", module: "TtlCache", goPackage: "ttl-cache", argument: "4500000" }
  , { name: "sales-join", module: "SalesJoin", goPackage: "sales-join", argument: "700000" }
  , { name: "json-diff", module: "JsonDiff", goPackage: "json-diff", argument: "25000" }
  , { name: "life-map", module: "LifeMap", goPackage: "life-map", argument: "60" }
  , { name: "token-bucket", module: "TokenBucket", goPackage: "token-bucket", argument: "9000000" }
  , { name: "string-similarity", module: "StringSimilarity", goPackage: "string-similarity", argument: "22000" }
  , { name: "kitchen-simulation", module: "KitchenSimulation", goPackage: "kitchen-simulation", argument: "1600000" }
  ]

-- | Builds both programs of each case, checks they print the same, and times them with hyperfine.
programSuite :: String -> String -> Array ProgramCase -> Suite
programSuite name modulePrefix cases =
  { name
  , detailHeaders: [ "peak RSS Go / Iris", "load" ]
  , measure
  }
  where
  measure :: forall r. Options -> Om r () (Array Row)
  measure options = for (selected options cases) \programCase -> do
    irisBinary <- buildWithIris name (modulePrefix <> "." <> programCase.module) programCase.name
    goBinary <- buildGo name ("./" <> programCase.goPackage) programCase.name
    irisOutput <- x irisBinary [ programCase.argument ]
    goOutput <- x goBinary [ programCase.argument ]
    load <- loadAverage
    measured <- hyperfine defaultBenchmark { commands = [ goBinary <> " " <> programCase.argument, irisBinary <> " " <> programCase.argument ], runs = options.runs }
    let goSide = medianOf (Array.index measured 0)
    let irisSide = medianOf (Array.index measured 1)
    pure
      { name: programCase.name
      , goSeconds: goSide.seconds
      , irisSeconds: irisSide.seconds
      , sameOutput: comparable goOutput == comparable irisOutput
      , details: [ decimals 0 goSide.mebibytes <> " / " <> decimals 0 irisSide.mebibytes <> " MiB", load ]
      }

  medianOf = maybe { seconds: 0.0, mebibytes: 0.0 } \side -> { seconds: side.medianWallSeconds, mebibytes: side.medianPeakMebibytes }

-- | Output with the differences in how the two sides print numbers and lists taken out.
comparable :: String -> String
comparable output = String.joinWith "\n" (Array.filter (_ /= "done") (linesOf (substitute [ ", " /\ ",", ".0]" /\ "]" ] (String.trim output))))

selected :: forall a. Options -> Array { name :: String | a } -> Array { name :: String | a }
selected { only } cases = if Array.null only then cases else Array.filter (\c -> Array.elem c.name only) cases

------------------------------------------------------------------------------------------------
-- One program for many benchmarks: the sweep

-- | The sweep's programs time each section themselves, on inputs of size n and 10 n, and print
-- | `section, size, nanoseconds, allocations, bytes, digest` per line. Both run in turns, `runs`
-- | times; a section whose Iris time grows three times faster than Go's from n to 10 n is flagged.
sweep :: Suite
sweep =
  { name: "sweep"
  , detailHeaders: [ "allocs Go / Iris", "bytes Go / Iris", "10n÷n Go", "10n÷n Iris", "complexity" ]
  , measure
  }
  where
  measure :: forall r. Options -> Om r () (Array Row)
  measure options = do
    irisBinary <- buildWithIris "sweep" "Sweep.Main" "sweep"
    goBinary <- buildGo "sweep" "." "sweep"
    outputs <- for (Array.replicate options.runs unit) \_ -> do
      goRun <- x goBinary ([] :: Array String)
      irisRun <- x irisBinary ([] :: Array String)
      pure { go: sweepLines goRun, iris: sweepLines irisRun }
    let goRuns = Array.concatMap _.go outputs
    let irisRuns = Array.concatMap _.iris outputs
    let sections = summarise goRuns irisRuns
    pure (Array.filter (\row -> Array.null options.only || Array.any (\name -> String.contains (Pattern name) row.name) options.only) (sectionRow sections <$> sections))

  sectionRow sections section = do
    let partner = Array.find (\other -> other.section == section.section && other.size /= section.size) sections
    let small = maybe section (\other -> if section.size < other.size then section else other) partner
    let large = maybe section (\other -> if section.size < other.size then other else section) partner
    let goGrowth = large.go.nanos `dividedBy` small.go.nanos
    let irisGrowth = large.iris.nanos `dividedBy` small.iris.nanos
    { name: section.section <> " " <> show section.size
    , goSeconds: section.go.nanos `dividedBy` 1.0e9
    , irisSeconds: section.iris.nanos `dividedBy` 1.0e9
    , sameOutput: section.sameDigest
    , details:
        [ count section.go.mallocs <> " / " <> count section.iris.mallocs
        , count section.go.bytes <> " / " <> count section.iris.bytes
        , decimals 1 goGrowth
        , decimals 1 irisGrowth
        , if irisGrowth >= 3.0 * goGrowth then "COMPLEXITY" else ""
        ]
    }

type SweepLine = { section :: String, size :: Int, nanos :: Number, mallocs :: Number, bytes :: Number, digest :: String }

type Medians = { nanos :: Number, mallocs :: Number, bytes :: Number }

type Section = { section :: String, size :: Int, go :: Medians, iris :: Medians, sameDigest :: Boolean }

sweepLines :: String -> Array SweepLine
sweepLines output = Array.mapMaybe sweepLine (linesOf (String.trim output))
  where
  sweepLine line = case String.split (Pattern "\t") line of
    [ section, size, nanos, mallocs, bytes, digest ] -> do
      { section, size: _, nanos: _, mallocs: _, bytes: _, digest } <$> Int.fromString size <*> Number.fromString nanos <*> Number.fromString mallocs <*> Number.fromString bytes
    _ -> Nothing

-- | The medians of every (section, size) Go printed, next to Iris's.
summarise :: Array SweepLine -> Array SweepLine -> Array Section
summarise goRuns irisRuns = Array.mapMaybe summariseKey keys
  where
  keys = Array.nubByEq sameKey goRuns
  sameKey a b = a.section == b.section && a.size == b.size
  summariseKey key = do
    goLines <- NonEmptyArray.fromArray (Array.filter (sameKey key) goRuns)
    irisLines <- NonEmptyArray.fromArray (Array.filter (sameKey key) irisRuns)
    pure
      { section: key.section
      , size: key.size
      , go: medians goLines
      , iris: medians irisLines
      , sameDigest: (NonEmptyArray.head goLines).digest == (NonEmptyArray.head irisLines).digest
      }
  medians lines = do
    let all = NonEmptyArray.toArray lines
    { nanos: middle (_.nanos <$> all), mallocs: middle (_.mallocs <$> all), bytes: middle (_.bytes <$> all) }
  middle = fromMaybe 0.0 <<< median

------------------------------------------------------------------------------------------------
-- Services: the CLIs and servers of services/

-- | A CLI on both sides with the same arguments, `{side}` standing for go or iris so each side
-- | writes files of its own, and standard input from `input` if there is one. `sameFiles` are
-- | files both write, which must hold the same JSON.
type CliCase =
  { name :: String
  , module :: String
  , goPackage :: String
  , arguments :: String
  , input :: Maybe FilePath
  , sameFiles :: Array String
  }

servicesCli :: Suite
servicesCli =
  { name: "services-cli"
  , detailHeaders: [ "peak RSS Go / Iris", "binary Go / Iris", "load" ]
  , measure
  }
  where
  cases =
    [ { name: "cli-log-stats", module: "LogStats", goPackage: "cli-log-stats", arguments: "--input - --since 2026-11-30T12:00:00Z", input: Just accessLog, sameFiles: [] }
    , { name: "cli-log-stats-tuned", module: "LogStatsTuned", goPackage: "cli-log-stats", arguments: "--input - --since 2026-11-30T12:00:00Z", input: Just accessLog, sameFiles: [] }
    , { name: "cli-json-transform", module: "JsonTransform", goPackage: "cli-json-transform", arguments: "--input " <> orders <> " --output " <> paid <> " --min-total 10000", input: Nothing, sameFiles: [ paid ] }
    , { name: "cli-startup", module: "Startup", goPackage: "cli-startup", arguments: "--version", input: Nothing, sameFiles: [] }
    , { name: "cli-tree-scan", module: "TreeScan", goPackage: "cli-tree-scan", arguments: "--root " <> tree, input: Nothing, sameFiles: [] }
    , { name: "cli-csv-report", module: "CsvReport", goPackage: "cli-csv-report", arguments: "--input " <> sales <> " --since 2026-03-01", input: Nothing, sameFiles: [] }
    , { name: "cli-csv-report-tuned", module: "CsvReportTuned", goPackage: "cli-csv-report", arguments: "--input - --since 2026-03-01", input: Just sales, sameFiles: [] }
    , { name: "cli-exec", module: "Exec", goPackage: "cli-exec", arguments: "--count 500", input: Nothing, sameFiles: [] }
    ]
  paid = serviceData / "paid-{side}.json"

  measure :: forall r. Options -> Om r () (Array Row)
  measure options = do
    makeServiceData
    buildDriver
    for (selected options cases) \cli -> do
      irisBinary <- buildServiceWithIris cli.module cli.name
      goBinary <- buildGo "services" ("./" <> cli.goPackage) cli.name
      let goCommand = goBinary <> " " <> substitute [ "{side}" /\ "go" ] cli.arguments
      let irisCommand = irisBinary <> " " <> substitute [ "{side}" /\ "iris" ] cli.arguments
      goOutput <- runWithInput goCommand cli.input
      irisOutput <- runWithInput irisCommand cli.input
      sameFiles <- for cli.sameFiles \file -> succeeds driver [ "same-json", substitute [ "{side}" /\ "go" ] file, substitute [ "{side}" /\ "iris" ] file ]
      sizes <- binarySizes goBinary irisBinary
      load <- loadAverage
      measured <- hyperfine defaultBenchmark { commands = [ goCommand, irisCommand ], runs = options.runs, input = cli.input }
      let goSide = medianOf (Array.index measured 0)
      let irisSide = medianOf (Array.index measured 1)
      pure
        { name: cli.name
        , goSeconds: goSide.seconds
        , irisSeconds: irisSide.seconds
        , sameOutput: goOutput == irisOutput && Array.all identity sameFiles
        , details: [ decimals 0 goSide.mebibytes <> " / " <> decimals 0 irisSide.mebibytes <> " MiB", sizes, load ]
        }

  runWithInput :: forall r. String -> Maybe FilePath -> Om r () String
  runWithInput command input = x "sh" [ "-c", command <> maybe "" (" < " <> _) input ]
  medianOf = maybe { seconds: 0.0, mebibytes: 0.0 } \side -> { seconds: side.medianWallSeconds, mebibytes: side.medianPeakMebibytes }

-- | What oha prints with `--output-format json`, and drive with `-json`, as far as it matters here.
type LoadResult = { summary :: { requestsPerSec :: Number }, latencyPercentiles :: { p50 :: Number, p99 :: Number } }

-- | A server on both sides, checked by `drive <check>` to answer alike and then loaded once per
-- | entry of `loads`. Each load is the command that loads one base URL for some seconds and
-- | prints oha's JSON. `seed` creates that many items on both first.
type ServerCase =
  { name :: String
  , module :: String
  , goPackage :: String
  , check :: String
  , seed :: Int
  , loads :: Array { name :: String, command :: Int -> String -> Array String }
  }

servicesServers :: Suite
servicesServers =
  { name: "services-servers"
  , detailHeaders: [ "req/s Go / Iris", "p50 Go / Iris", "p99 Go / Iris", "binary Go / Iris", "load" ]
  , measure
  }
  where
  cases =
    [ { name: "http-static", module: "HttpStatic", goPackage: "http-static", check: "check-static", seed: 0, loads: staticLoads }
    , { name: "http-static-plain", module: "HttpStaticPlain", goPackage: "http-static", check: "check-static", seed: 0, loads: staticLoads }
    , { name: "http-json-api", module: "HttpJsonApi", goPackage: "http-json-api", check: "check-json-api", seed: 1000, loads: jsonApiLoads }
    , { name: "connect", module: "PricingServer", goPackage: "connect-service", check: "check-connect", seed: 0, loads: connectLoads }
    ]
  staticLoads =
    [ { name: "plaintext", command: oha [] "/plaintext" }
    , { name: "json", command: oha [] "/json" }
    , { name: "echo", command: oha [ "-H", "x-echo: hello there" ] "/echo" }
    ]
  jsonApiLoads =
    [ { name: "get", command: oha [] "/items/500" }
    , { name: "list", command: oha [] "/items?tag=work&done=false&offset=20&limit=20" }
    , { name: "update", command: oha [ "-m", "PUT", "-T", "application/json", "-d", """{"title":"Load test","tags":["work","load"],"priority":3,"done":false}""" ] "/items/700" }
    , { name: "create", command: oha [ "-m", "POST", "-T", "application/json", "-d", """{"title":"Another one","tags":["load"],"priority":2}""" ] "/items" }
    ]
  connectLoads =
    [ { name: "unary", command: drive [ "-rpc", "quote" ] }
    , { name: "streaming", command: drive [ "-rpc", "price-list", "-entries", "100" ] }
    , { name: "streaming-8conns", command: drive [ "-rpc", "price-list", "-entries", "100", "-conns", "8" ] }
    ]
  oha extra route seconds base = [ "oha", "-z", show seconds <> "s", "-c", "64", "--no-tui", "--output-format", "json" ] <> extra <> [ base <> route ]
  drive extra seconds base = [ driver, "load-connect", "-url", base, "-c", "64", "-d", show seconds <> "s", "-json" ] <> extra

  measure :: forall r. Options -> Om r () (Array Row)
  measure options = do
    buildDriver
    Array.concat <$> for (selected options cases) (measureServer options)

  measureServer :: forall r. Options -> ServerCase -> Om r () (Array Row)
  measureServer options server = do
    irisBinary <- buildServiceWithIris server.module server.name
    goBinary <- buildGo "services" ("./" <> server.goPackage) server.name
    sizes <- binarySizes goBinary irisBinary
    goServer <- startServer goBinary goPort
    irisServer <- startServer irisBinary irisPort
    same <- succeeds driver [ server.check, goBase, irisBase ]
    when (server.seed > 0) do
      x_ driver [ "seed", goBase, show server.seed ]
      x_ driver [ "seed", irisBase, show server.seed ]
    rows <- for server.loads \load -> do
      runs <- for (Array.range 1 (max 1 options.runs)) \_ -> do
        goRun <- loadOnce (load.command options.seconds goBase)
        irisRun <- loadOnce (load.command options.seconds irisBase)
        pure { goRun, irisRun }
      machineLoad <- loadAverage
      let goSide = medianLoad (runs <#> _.goRun)
      let irisSide = medianLoad (runs <#> _.irisRun)
      pure
        { name: server.name <> " " <> load.name
        , goSeconds: 1.0 `dividedBy` goSide.perSecond
        , irisSeconds: 1.0 `dividedBy` irisSide.perSecond
        , sameOutput: same
        , details:
            [ decimals 0 goSide.perSecond <> " / " <> decimals 0 irisSide.perSecond
            , seconds goSide.p50 <> " / " <> seconds irisSide.p50
            , seconds goSide.p99 <> " / " <> seconds irisSide.p99
            , sizes
            , machineLoad
            ]
        }
    stopServer goServer
    stopServer irisServer
    pure rows

  goPort = 18180
  irisPort = 18181
  goBase = "http://127.0.0.1:" <> show goPort
  irisBase = "http://127.0.0.1:" <> show irisPort

  startServer :: forall r. FilePath -> Int -> Om r () ExecaProcess
  startServer binary port = do
    server <- spawnWith binary [ show port ] (_ { stdout = Just ignore, stderr = Just ignore })
    x_ driver [ "wait", "127.0.0.1:" <> show port ]
    pure server

  stopServer :: forall r. ExecaProcess -> Om r () Unit
  stopServer server = do
    _ <- server.kill # liftAff
    void (server.getResult # liftAff)

  loadOnce :: forall r. Array String -> Om r () LoadResult
  loadOnce command = case Array.uncons command of
    Just { head: tool, tail } -> x tool tail <#> \output -> either (const noLoad) identity (readJSON output)
    Nothing -> pure noLoad
  noLoad = { summary: { requestsPerSec: 0.0 }, latencyPercentiles: { p50: 0.0, p99: 0.0 } }
  medianLoad results =
    { perSecond: fromMaybe 0.0 (median (results <#> _.summary.requestsPerSec))
    , p50: fromMaybe 0.0 (median (results <#> _.latencyPercentiles.p50))
    , p99: fromMaybe 0.0 (median (results <#> _.latencyPercentiles.p99))
    }

-- | The inputs of the CLIs, made once by services/go/makedata: about 200 MB of access log, 100 MB
-- | of orders, 140 MB of sales CSV and a tree of 50,000 files.
makeServiceData :: forall r. Om r () Unit
makeServiceData = do
  maker <- buildGo "services" "./makedata" "makedata"
  mkdirp serviceData
  for_ [ "logs" /\ "3300000" /\ accessLog, "orders" /\ "300000" /\ orders, "csv" /\ "2500000" /\ sales, "tree" /\ "50000" /\ tree ] \(kind /\ count /\ path) -> do
    missing <- access path
    when (isJust missing) (x_ maker [ kind, count, path ])

buildDriver :: forall r. Om r () Unit
buildDriver = void (buildGo "services" "./drive" "drive")

serviceData :: FilePath
serviceData = "gen" / "services" / "data"

accessLog :: FilePath
accessLog = serviceData / "access.log"

orders :: FilePath
orders = serviceData / "orders.json"

sales :: FilePath
sales = serviceData / "sales.csv"

tree :: FilePath
tree = serviceData / "tree"

-- | services/go/drive, which checks, seeds and loads the servers; built by `buildDriver`.
driver :: FilePath
driver = "bin" / "services" / "go-drive"

-- | Whether a program ends well, without failing the script when it doesn't.
succeeds :: forall r. FilePath -> Array String -> Om r () Boolean
succeeds program arguments = do
  running <- spawnWith program arguments identity
  result <- running.getResult # liftAff
  unless (result.exitCode == Just 0) (log result.stdout)
  pure (result.exitCode == Just 0)

binarySizes :: forall r. FilePath -> FilePath -> Om r () String
binarySizes goBinary irisBinary = do
  goBytes <- x "stat" [ "-f", "%z", goBinary ]
  irisBytes <- x "stat" [ "-f", "%z", irisBinary ]
  pure (mebibytes goBytes <> " / " <> mebibytes irisBytes <> " MiB")
  where
  mebibytes text = decimals 1 (fromMaybe 0.0 (Number.fromString (String.trim text)) `dividedBy` 1048576.0)

-- | Compiles an entry point of services/, which is a Spago workspace of its own on the Go
-- | package set, to gen/services/<name> and builds it into bin/services/iris-<name>.
buildServiceWithIris :: forall r. String -> String -> Om r () FilePath
buildServiceWithIris entryModule name = do
  iris <- envOr "IRIS" "iris" >>= envOr "BENCH_IRIS"
  root <- cwd # liftEffect
  let generated = root / "gen" / "services" / name
  removeDir generated
  services <- envOr "SERVICES_DIR" "services"
  _ <- xWith iris [ "go", "-p", "services-bench", "--entry", "Services." <> entryModule <> ".main", generated ] (_ { cwd = Just services })
  mkdirp ("bin" / "services")
  let binary = root / "bin" / "services" / ("iris-" <> name)
  _ <- xWith "go" [ "build", "-o", binary, "." ] (_ { cwd = Just generated })
  pure binary

------------------------------------------------------------------------------------------------
-- Building

-- | Compiles the entry point of a suite's PureScript to Go with Iris, straight into
-- | gen/<suite>/<name>, and builds the program there into bin/<suite>/iris-<name>. Each entry
-- | has a directory of its own, so benchmarks running at the same time never share one.
buildWithIris :: forall r. String -> String -> String -> Om r () FilePath
buildWithIris suite entryModule name = do
  iris <- envOr "IRIS" "iris" >>= envOr "BENCH_IRIS"
  root <- cwd # liftEffect
  removeDir generated
  x_ iris [ "go", "-p", suite <> "-bench", "--entry", entryModule <> ".main", generated ]
  mkdirp ("bin" / suite)
  let binary = root / "bin" / suite / ("iris-" <> name)
  _ <- xWith "go" [ "build", "-o", binary, "." ] (_ { cwd = Just generated })
  pure binary
  where
  generated = "gen" / suite / name

-- | Builds a package of a suite's hand-written Go into bin/<suite>/go-<name>.
buildGo :: forall r. String -> String -> String -> Om r () FilePath
buildGo suite goPackage name = do
  root <- cwd # liftEffect
  let binary = root / "bin" / suite / ("go-" <> name)
  mkdirp ("bin" / suite)
  _ <- xWith "go" [ "build", "-o", binary, goPackage ] (_ { cwd = Just (suite / "go") })
  pure binary

------------------------------------------------------------------------------------------------
-- Small things

-- | The machine's load averages over 1, 5 and 15 minutes, to tell a noisy run from a slow one.
loadAverage :: forall r. Om r () String
loadAverage = do
  averages <- x "sysctl" [ "-n", "vm.loadavg" ]
  pure (String.trim (substitute [ "{" /\ "", "}" /\ "" ] averages))

seconds :: Number -> String
seconds value
  | value >= 1.0 = decimals 3 value <> " s"
  | value >= 0.001 = decimals 2 (value * 1000.0) <> " ms"
  | value >= 0.000001 = decimals 1 (value * 1.0e6) <> " µs"
  | otherwise = decimals 0 (value * 1.0e9) <> " ns"

count :: Number -> String
count value
  | value >= 1.0e6 = decimals 1 (value `dividedBy` 1.0e6) <> "M"
  | value >= 1.0e3 = decimals 1 (value `dividedBy` 1.0e3) <> "k"
  | otherwise = decimals 0 value

-- | Division; Script.Prelude's `/` joins paths.
dividedBy :: Number -> Number -> Number
dividedBy = div
