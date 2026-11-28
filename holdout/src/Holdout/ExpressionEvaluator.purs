-- | A calculator for formulas over named quantities: each formula is tokenized, parsed by
-- | recursive descent into a syntax tree and evaluated against the quantities' values. Division
-- | truncates towards zero, and dividing by zero is an error rather than a crash.
module Holdout.ExpressionEvaluator (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either, hush, isLeft)
import Data.Foldable (foldl, sum)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Ord (abs)
import Data.String (joinWith)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Data.Unfoldable (unfoldr)
import Effect.Console (log)
import Holdout.Input (inputSize)
import Holdout.Random (Drawn, checksumStep, draw, drawMany)

main :: Effect Unit
main = do
  formulaCount <- inputSize 200000
  let formulas = (drawMany formulaCount randomFormula 2024).value
  let outcomes = formulas <#> calculate
  log (fromMaybe "" (Array.head formulas) <> " = " <> maybe "" (describe <<< _.result) (Array.head outcomes))
  log ("formulas " <> show formulaCount <> ", tokens " <> show (sum (outcomes <#> _.tokenCount)) <> ", divisions by zero " <> show (Array.length (Array.filter (isLeft <<< _.result) outcomes)))
  log ("checksum " <> show (foldl checksumStep 0 (Array.mapMaybe (hush <<< _.result) outcomes <#> abs)))
  where
  calculate formula = do
    let tokens = tokenize formula
    { tokenCount: Array.length tokens, result: parse tokens >>= evaluate quantities }
  describe = either ("error: " <> _) show

-- | Every quantity a formula can mention, worth 1 to 9.
quantities :: Map String Int
quantities = Map.fromFoldable (Array.mapWithIndex (\index name -> name /\ (1 + index `mod` 9)) quantityNames)

quantityNames :: Array String
quantityNames = [ "width", "height", "depth", "rate", "count", "price", "tax", "margin", "speed", "time", "volume", "weight", "total", "offset", "scale", "bonus" ]

------------------------------------------------------------------------------------------------
-- Tokens

data Token = NumberToken Int | NameToken String | OperatorToken Operator | OpenParenthesis | CloseParenthesis

data Operator = Plus | Minus | Times | DividedBy

derive instance Eq Operator

tokenize :: String -> Array Token
tokenize text = unfoldr tokenAt 0
  where
  tokenAt position = case CodeUnits.charAt position text of
    Nothing -> Nothing
    Just character
      | isDigit character -> number (CodeUnits.takeWhile isDigit (CodeUnits.drop position text)) position
      | isLetter character -> name (CodeUnits.takeWhile isLetter (CodeUnits.drop position text)) position
      | otherwise -> maybe (tokenAt (position + 1)) (\token -> Just (token /\ (position + 1))) (symbol character)

  number digits position = Just (NumberToken (fromMaybe 0 (Int.fromString digits)) /\ (position + CodeUnits.length digits))
  name letters position = Just (NameToken letters /\ (position + CodeUnits.length letters))

  symbol = case _ of
    '+' -> Just (OperatorToken Plus)
    '-' -> Just (OperatorToken Minus)
    '*' -> Just (OperatorToken Times)
    '/' -> Just (OperatorToken DividedBy)
    '(' -> Just OpenParenthesis
    ')' -> Just CloseParenthesis
    _ -> Nothing

  isDigit character = character >= '0' && character <= '9'
  isLetter character = character >= 'a' && character <= 'z'

------------------------------------------------------------------------------------------------
-- Parsing

data Expression = Literal Int | Quantity String | Binary Operator Expression Expression

-- | An expression and the position of the first token after it.
type Parsed = { expression :: Expression, next :: Int }

-- | sum = product (("+" | "-") product)*, product = factor (("*" | "/") factor)*,
-- | factor = number | name | "(" sum ")"
parse :: Array Token -> Either String Expression
parse tokens = parseSum 0 >>= wholeInput
  where
  wholeInput parsed
    | parsed.next == Array.length tokens = Right parsed.expression
    | otherwise = Left "unexpected token"

  parseSum position = parseProduct position >>= moreTerms
  moreTerms left = continueWith [ Plus, Minus ] parseProduct moreTerms left

  parseProduct position = parseFactor position >>= moreFactors
  moreFactors left = continueWith [ Times, DividedBy ] parseFactor moreFactors left

  continueWith operators parseOperand continue left = case Array.index tokens left.next of
    Just (OperatorToken operator) | Array.elem operator operators -> do
      right <- parseOperand (left.next + 1)
      continue { expression: Binary operator left.expression right.expression, next: right.next }
    _ -> Right left

  parseFactor position = case Array.index tokens position of
    Just (NumberToken value) -> Right { expression: Literal value, next: position + 1 }
    Just (NameToken name) -> Right { expression: Quantity name, next: position + 1 }
    Just OpenParenthesis -> parseSum (position + 1) >>= closed
    _ -> Left "expected a number, a name or ("

  closed inner = case Array.index tokens inner.next of
    Just CloseParenthesis -> Right inner { next = inner.next + 1 }
    _ -> Left "expected )"

------------------------------------------------------------------------------------------------
-- Evaluation

evaluate :: Map String Int -> Expression -> Either String Int
evaluate values = case _ of
  Literal value -> Right value
  Quantity name -> maybe (Left ("unknown quantity " <> name)) Right (Map.lookup name values)
  Binary operator left right -> do
    a <- evaluate values left
    b <- evaluate values right
    apply operator a b
  where
  apply Plus a b = Right (a + b)
  apply Minus a b = Right (a - b)
  apply Times a b = Right (a * b)
  apply DividedBy _ 0 = Left "division by zero"
  apply DividedBy a b = Right (Int.quot a b)

------------------------------------------------------------------------------------------------
-- Random formulas

-- | A formula of up to four terms of up to two factors, with one level of parentheses.
randomFormula :: Int -> Drawn String
randomFormula seed = do
  let drawn = randomSum 1 seed
  { value: joinWith " " drawn.value, seed: drawn.seed }

randomSum :: Int -> Int -> Drawn (Array String)
randomSum depth = randomChain 4 additive (randomProduct depth)
  where
  additive choice = if choice < 2 then "+" else "-"

randomProduct :: Int -> Int -> Drawn (Array String)
randomProduct depth = randomChain 2 multiplicative (randomFactor depth)
  where
  multiplicative choice = if choice == 3 then "/" else "*"

-- | Up to `most` operands, with an operator drawn before each one after the first.
randomChain :: Int -> (Int -> String) -> (Int -> Drawn (Array String)) -> Int -> Drawn (Array String)
randomChain most operatorFor randomOperand seed = do
  let extra = draw most seed
  let first = randomOperand extra.seed
  let rest = drawMany extra.value operatorAndOperand first.seed
  { value: first.value <> Array.concat rest.value, seed: rest.seed }
  where
  operatorAndOperand seed' = do
    let operator = draw 4 seed'
    let operand = randomOperand operator.seed
    { value: [ operatorFor operator.value ] <> operand.value, seed: operand.seed }

randomFactor :: Int -> Int -> Drawn (Array String)
randomFactor depth seed = do
  let choice = draw 4 seed
  if depth > 0 && choice.value == 0 then parenthesised (randomSum (depth - 1) choice.seed)
  else if choice.value == 1 then drawnAs show (draw 10 choice.seed)
  else drawnAs (\index -> fromMaybe "" (Array.index quantityNames index)) (draw 16 choice.seed)
  where
  parenthesised inner = inner { value = [ "(" ] <> inner.value <> [ ")" ] }
  drawnAs toText drawn = { value: [ toText drawn.value ], seed: drawn.seed }
