-- | A spreadsheet: cells hold numbers or formulas like `=A3+B7*2` and `=SUM(C1:C9)`. Formulas
-- | are parsed, evaluated in dependency order, cycles and bad references become errors, and
-- | editing the first row recalculates only the cells that depend on it.
module Holdout4.Spreadsheet (main) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (checksumStep, randomInts, randomRows)

type CellName = String

data Expr
  = Literal Int
  | Reference CellName
  | SumOf CellName CellName
  | Binary Operator Expr Expr

data Operator = Plus | Minus | Times | Divide

data CellError = BadReference | DivisionByZero | Cycle | ParseError

derive instance Eq CellError
derive instance Ord CellError

instance Show CellError where
  show = case _ of
    BadReference -> "#REF!"
    DivisionByZero -> "#DIV/0!"
    Cycle -> "#CYCLE!"
    ParseError -> "#PARSE!"

type Value = Either CellError Int

type Sheet = Map CellName (Maybe Expr)

data Token = NumberToken Int | NameToken String | SymbolToken Char

main :: Effect Unit
main = do
  rowCount <- inputSize 8000
  let sheet = generateSheet rowCount <#> parseCell
  let graph = dependencies sheet
  let waves = evaluationWaves sheet graph
  let order = Array.concat waves
  let values = calculate sheet order
  log ("cells: " <> show (Map.size sheet))
  log ("evaluation waves: " <> show (Array.length waves))
  for_ (Map.toUnfoldable (errorCounts values) :: Array _) \(error /\ count) ->
    log (show error <> ": " <> show count)
  log ("checksum: " <> show (sheetChecksum values))
  for_ (Array.range 1 5) \round -> do
    let edits = firstRowEdits round
    let affected = dependentsOf graph (Map.keys edits)
    let edited = Map.union (edits <#> Just <<< Literal) sheet
    let recalculated = recalculate edited (Array.filter (flip Set.member affected) order) values
    log ("edit " <> show round <> ": " <> show (Set.size affected) <> " cells recalculated, checksum " <> show (sheetChecksum recalculated))

------------------------------------------------------------------------------------------------
-- Evaluating

calculate :: Sheet -> Array CellName -> Map CellName Value
calculate sheet order = Map.union (recalculate sheet order Map.empty) (sheet $> Left Cycle)

recalculate :: Sheet -> Array CellName -> Map CellName Value -> Map CellName Value
recalculate sheet order values = foldl evaluateCell values order
  where
  evaluateCell known name = Map.insert name (cellValue known (join (Map.lookup name sheet))) known
  cellValue known = case _ of
    Just expr -> evaluate known expr
    Nothing -> Left ParseError

evaluate :: Map CellName Value -> Expr -> Value
evaluate values = case _ of
  Literal n -> Right n
  Reference name -> lookupCell name
  SumOf from to -> foldl (\total n -> (total + n) `mod` modulus) 0 <$> traverse lookupCell (cellRange from to)
  Binary operator left right -> do
    a <- evaluate values left
    b <- evaluate values right
    combine operator a b
  where
  lookupCell name = fromMaybe (Left BadReference) (Map.lookup name values)

combine :: Operator -> Int -> Int -> Value
combine operator a b = case operator of
  Plus -> Right ((a + b) `mod` modulus)
  Minus -> Right ((a - b) `mod` modulus)
  Times -> Right ((a * b) `mod` modulus)
  Divide
    | b == 0 -> Left DivisionByZero
    | otherwise -> Right (a / b)

modulus :: Int
modulus = 1000003

------------------------------------------------------------------------------------------------
-- Dependencies

type Graph = { dependents :: Map CellName (Array CellName), waiting :: Map CellName Int }

dependencies :: Sheet -> Graph
dependencies sheet =
  { dependents: Map.fromFoldableWith (<>) (Map.toUnfoldable inputs >>= \(cell /\ needs) -> needs <#> \need -> need /\ [ cell ])
  , waiting: Array.length <$> inputs
  }
  where
  inputs = sheet <#> \expr -> Array.filter (flip Map.member sheet) (maybe [] references expr)
  maybe fallback f = case _ of
    Just x -> f x
    Nothing -> fallback

references :: Expr -> Array CellName
references = case _ of
  Literal _ -> []
  Reference name -> [ name ]
  SumOf from to -> cellRange from to
  Binary _ left right -> references left <> references right

-- | Kahn's algorithm a wave at a time: every cell in a wave only needs cells of earlier waves.
evaluationWaves :: Sheet -> Graph -> Array (Array CellName)
evaluationWaves sheet graph = unfoldr nextWave { ready: Array.filter (\name -> Map.lookup name graph.waiting == Just 0) (Array.fromFoldable (Map.keys sheet)), waiting: graph.waiting }
  where
  nextWave :: { ready :: Array CellName, waiting :: Map CellName Int } -> Maybe (Array CellName /\ { ready :: Array CellName, waiting :: Map CellName Int })
  nextWave { ready, waiting }
    | Array.null ready = Nothing
    | otherwise = do
        let unlocked = ready >>= \name -> fromMaybe [] (Map.lookup name graph.dependents)
        let lowered = foldl (\counts name -> Map.update (\n -> Just (n - 1)) name counts) waiting unlocked
        let freed = Array.nub (Array.filter (\name -> Map.lookup name lowered == Just 0) unlocked)
        Just (ready /\ { ready: freed, waiting: lowered })

dependentsOf :: Graph -> Set CellName -> Set CellName
dependentsOf graph start = spread start (Array.fromFoldable start)
  where
  spread seen frontier
    | Array.null frontier = seen
    | otherwise = do
        let next = Array.nub (Array.filter (\name -> not (Set.member name seen)) (frontier >>= \name -> fromMaybe [] (Map.lookup name graph.dependents)))
        spread (Set.union seen (Set.fromFoldable next)) next

cellRange :: CellName -> CellName -> Array CellName
cellRange from to = case rowOf from, rowOf to of
  Just first, Just last -> Array.range first last <#> \row -> String.take 1 from <> show row
  _, _ -> []
  where
  rowOf name = Int.fromString (String.drop 1 name)

------------------------------------------------------------------------------------------------
-- Parsing

parseCell :: String -> Maybe Expr
parseCell source = case String.stripPrefix (Pattern "=") source of
  Just formula -> case expression (tokenize formula) of
    Just (expr /\ []) -> Just expr
    _ -> Nothing
  Nothing -> Literal <$> Int.fromString source

tokenize :: String -> Array Token
tokenize source = unfoldr nextToken 0
  where
  nextToken at = CodeUnits.charAt at source <#> \char ->
    if isDigit char then do
      let digits = CodeUnits.takeWhile isDigit (CodeUnits.drop at source)
      NumberToken (fromMaybe 0 (Int.fromString digits)) /\ (at + CodeUnits.length digits)
    else if isLetter char then do
      let name = CodeUnits.takeWhile (\c -> isLetter c || isDigit c) (CodeUnits.drop at source)
      NameToken name /\ (at + CodeUnits.length name)
    else SymbolToken char /\ (at + 1)
  isDigit c = c >= '0' && c <= '9'
  isLetter c = c >= 'A' && c <= 'Z'

type Parser = Array Token -> Maybe (Expr /\ Array Token)

expression :: Parser
expression tokens = do
  first /\ rest <- term tokens
  moreTerms first rest
  where
  moreTerms left remaining = case Array.uncons remaining of
    Just { head: SymbolToken '+', tail } -> continueWith Plus left tail
    Just { head: SymbolToken '-', tail } -> continueWith Minus left tail
    _ -> Just (left /\ remaining)
  continueWith operator left remaining = do
    right /\ rest <- term remaining
    moreTerms (Binary operator left right) rest

term :: Parser
term tokens = do
  first /\ rest <- factor tokens
  moreFactors first rest
  where
  moreFactors left remaining = case Array.uncons remaining of
    Just { head: SymbolToken '*', tail } -> continueWith Times left tail
    Just { head: SymbolToken '/', tail } -> continueWith Divide left tail
    _ -> Just (left /\ remaining)
  continueWith operator left remaining = do
    right /\ rest <- factor remaining
    moreFactors (Binary operator left right) rest

factor :: Parser
factor tokens = case Array.uncons tokens of
  Just { head: NumberToken n, tail } -> Just (Literal n /\ tail)
  Just { head: NameToken "SUM", tail } -> case Array.take 5 tail of
    [ SymbolToken '(', NameToken from, SymbolToken ':', NameToken to, SymbolToken ')' ] -> Just (SumOf from to /\ Array.drop 5 tail)
    _ -> Nothing
  Just { head: NameToken name, tail } -> Just (Reference name /\ tail)
  Just { head: SymbolToken '(', tail } -> do
    inner /\ rest <- expression tail
    case Array.uncons rest of
      Just { head: SymbolToken ')', tail: after } -> Just (inner /\ after)
      _ -> Nothing
  _ -> Nothing

------------------------------------------------------------------------------------------------
-- Reports

errorCounts :: Map CellName Value -> Map CellError Int
errorCounts values = Map.fromFoldableWith (+) (Array.mapMaybe errorOf (Array.fromFoldable (Map.values values)))
  where
  errorOf = case _ of
    Left error -> Just (error /\ 1)
    Right _ -> Nothing

sheetChecksum :: Map CellName Value -> Int
sheetChecksum = foldl step 0
  where
  step total = case _ of
    Right n -> checksumStep total n
    Left error -> checksumStep total (fromMaybe 0 (toCharCode <$> CodeUnits.charAt 1 (show error)))

------------------------------------------------------------------------------------------------
-- The sheet

columns :: Array String
columns = [ "A", "B", "C", "D", "E", "F", "G", "H" ]

cellName :: Int -> Int -> CellName
cellName column row = fromMaybe "A" (Array.index columns column) <> show row

firstRowEdits :: Int -> Map CellName Int
firstRowEdits round = Map.fromFoldable (Array.mapWithIndex (\column value -> cellName column 1 /\ value) (randomInts (900 + round) 8 1000))

generateSheet :: Int -> Map CellName String
generateSheet rowCount = Map.fromFoldable (Array.mapWithIndex cell (randomRows 31 (rowCount * 8) 4 1000000))
  where
  cell index row = do
    let r = index / 8 + 1
    let c = index `mod` 8
    cellName c r /\ case row of
      [ kind, a, b, d ] -> source r c (kind `mod` 10) a b d
      _ -> "0"

  source r c kind a b d
    | r == 1 || kind < 3 = show (a `mod` 1000)
    | r `mod` 400 == 0 && c == 0 = "=B" <> show r <> "+1"
    | r `mod` 400 == 0 && c == 1 = "=A" <> show r <> "*2"
    | d `mod` 293 == 0 = "=" <> reference r a <> "+"
    | kind < 5 = "=" <> reference r a <> "+" <> reference r b
    | kind == 5 = "=" <> reference r a <> "*" <> show (2 + b `mod` 8)
    | kind == 6 = "=SUM(" <> cellName ((a / 7) `mod` 8) (max 1 (r - 1 - b `mod` 30)) <> ":" <> cellName ((a / 7) `mod` 8) (r - 1) <> ")"
    | kind == 7 = "=" <> reference r a <> "/" <> reference r b
    | kind == 8 = "=(" <> reference r a <> "-" <> reference r b <> ")*" <> show (1 + d `mod` 5)
    | otherwise = "=" <> reference r a <> "+" <> show (d `mod` 100) <> "-" <> reference r b

  reference r x
    | x `mod` 500 == 0 = cellName ((x / 7) `mod` 8) (rowCount + 5)
    | otherwise = cellName ((x / 7) `mod` 8) (r - 1 - x `mod` (min (r - 1) 40))
