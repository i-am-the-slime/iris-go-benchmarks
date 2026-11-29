-- | A tiny calculator language: statements like `alpha = (beta + 3) * 7` and `print alpha < 9`,
-- | tokenized, parsed by recursive descent and evaluated in arithmetic modulo a prime. Many small
-- | generated programs are run; some fail to parse, use unknown variables or divide by zero.
module Holdout3.Calculator (main) where

import Prelude

import Control.Lazy (class Lazy, defer)
import Control.Monad.State (State, evalState, state)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldM, foldl)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (sequence, traverse)
import Data.Tuple.Nested ((/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, draw)

main :: Effect Unit
main = do
  programCount <- inputSize 40000
  let sources = evalState (sequence (Array.replicate programCount generateProgram)) 20261129
  let summary = foldl recordOutcome emptySummary (sources <#> runProgram)
  log ("programs: " <> show programCount)
  log ("succeeded: " <> show summary.succeeded)
  log ("parse failures: " <> show summary.parseFailures)
  log ("unknown variables: " <> show summary.unknownVariables)
  log ("divisions by zero: " <> show summary.divisionsByZero)
  log ("printed values: " <> show summary.printedValues)
  log ("checksum: " <> show summary.checksum)

------------------------------------------------------------------------------------------------
-- The language

data Token = Number Int | Name String | Symbol Char | Unexpected Char

derive instance Eq Token

data Operator = Plus | Minus | Times | Divide | Remainder | Less

data Expr
  = Literal Int
  | Variable String
  | Binary Operator Expr Expr
  | Choice Expr Expr Expr

data Statement = Assign String Expr | Print Expr

data Failure = ParseFailure Int | UnknownVariable String | DivisionByZero

type Environment = Map String Int

modulus :: Int
modulus = 32749

------------------------------------------------------------------------------------------------
-- Tokenizing

tokenize :: String -> Array Token
tokenize source = unfoldr nextToken 0
  where
  characters = CodeUnits.toCharArray source

  nextToken position = Array.index characters position >>= tokenStartingWith position

  tokenStartingWith position character
    | character == ' ' = nextToken (position + 1)
    | isDigit character = do
        let end = endOfRun isDigit position
        Just (Number (fromMaybe 0 (Int.fromString (slice position end))) /\ end)
    | isLetter character = do
        let end = endOfRun isLetter position
        Just (Name (slice position end) /\ end)
    | String.contains (Pattern (CodeUnits.singleton character)) "+-*/%<?:=()" = Just (Symbol character /\ (position + 1))
    | otherwise = Just (Unexpected character /\ (position + 1))

  endOfRun belongs position = case Array.index characters position of
    Just character | belongs character -> endOfRun belongs (position + 1)
    _ -> position

  slice start end = CodeUnits.slice start end source

  isDigit character = character >= '0' && character <= '9'
  isLetter character = character >= 'a' && character <= 'z'

------------------------------------------------------------------------------------------------
-- Parsing

type Cursor = { tokens :: Array Token, position :: Int }

newtype Parser a = Parser (Cursor -> Either Failure { value :: a, cursor :: Cursor })

instance Functor Parser where
  map f (Parser parse) = Parser \cursor -> parse cursor <#> \parsed -> parsed { value = f parsed.value }

instance Apply Parser where
  apply parseFunction parseArgument = do
    f <- parseFunction
    argument <- parseArgument
    pure (f argument)

instance Applicative Parser where
  pure value = Parser \cursor -> Right { value, cursor }

instance Bind Parser where
  bind (Parser parse) continue = Parser \cursor -> case parse cursor of
    Left failure -> Left failure
    Right parsed -> runParser (continue parsed.value) parsed.cursor

instance Monad Parser

instance Lazy (Parser a) where
  defer makeParser = Parser \cursor -> runParser (makeParser unit) cursor

runParser :: forall a. Parser a -> Cursor -> Either Failure { value :: a, cursor :: Cursor }
runParser (Parser parse) = parse

peek :: Parser (Maybe Token)
peek = Parser \cursor -> Right { value: Array.index cursor.tokens cursor.position, cursor }

advance :: Parser Unit
advance = Parser \cursor -> Right { value: unit, cursor: cursor { position = cursor.position + 1 } }

failHere :: forall a. Parser a
failHere = Parser \cursor -> Left (ParseFailure cursor.position)

expectSymbol :: Char -> Parser Unit
expectSymbol wanted = do
  next <- peek
  if next == Just (Symbol wanted) then advance else failHere

parseStatement :: String -> Either Failure Statement
parseStatement source = do
  let tokens = tokenize source
  parsed <- runParser statement { tokens, position: 0 }
  if parsed.cursor.position == Array.length tokens then Right parsed.value else Left (ParseFailure parsed.cursor.position)

statement :: Parser Statement
statement = do
  first <- peek
  case first of
    Just (Name "print") -> advance *> (Print <$> expression)
    Just (Name target) -> do
      advance
      expectSymbol '='
      Assign target <$> expression
    _ -> failHere

expression :: Parser Expr
expression = defer \_ -> do
  condition <- comparison
  next <- peek
  case next of
    Just (Symbol '?') -> do
      advance
      whenTrue <- expression
      expectSymbol ':'
      whenFalse <- expression
      pure (Choice condition whenTrue whenFalse)
    _ -> pure condition

comparison :: Parser Expr
comparison = defer \_ -> do
  left <- sum
  next <- peek
  case next of
    Just (Symbol '<') -> advance *> (Binary Less left <$> sum)
    _ -> pure left

sum :: Parser Expr
sum = defer \_ -> product >>= leftAssociative additiveOperator product

product :: Parser Expr
product = defer \_ -> atom >>= leftAssociative multiplicativeOperator atom

leftAssociative :: (Token -> Maybe Operator) -> Parser Expr -> Expr -> Parser Expr
leftAssociative operatorOf operand left = do
  next <- peek
  case next >>= operatorOf of
    Just operator -> do
      advance
      right <- operand
      leftAssociative operatorOf operand (Binary operator left right)
    Nothing -> pure left

additiveOperator :: Token -> Maybe Operator
additiveOperator = case _ of
  Symbol '+' -> Just Plus
  Symbol '-' -> Just Minus
  _ -> Nothing

multiplicativeOperator :: Token -> Maybe Operator
multiplicativeOperator = case _ of
  Symbol '*' -> Just Times
  Symbol '/' -> Just Divide
  Symbol '%' -> Just Remainder
  _ -> Nothing

atom :: Parser Expr
atom = defer \_ -> do
  next <- peek
  case next of
    Just (Number value) -> advance $> Literal value
    Just (Name name) -> advance $> Variable name
    Just (Symbol '(') -> do
      advance
      inner <- expression
      expectSymbol ')'
      pure inner
    _ -> failHere

------------------------------------------------------------------------------------------------
-- Evaluating

evaluate :: Environment -> Expr -> Either Failure Int
evaluate environment = case _ of
  Literal value -> Right value
  Variable name -> maybe (Left (UnknownVariable name)) Right (Map.lookup name environment)
  Binary operator left right -> do
    a <- evaluate environment left
    b <- evaluate environment right
    applyOperator operator a b
  Choice condition whenTrue whenFalse -> do
    decided <- evaluate environment condition
    evaluate environment (if decided /= 0 then whenTrue else whenFalse)

applyOperator :: Operator -> Int -> Int -> Either Failure Int
applyOperator operator a b = case operator of
  Plus -> Right ((a + b) `mod` modulus)
  Minus -> Right ((a - b) `mod` modulus)
  Times -> Right ((a * b) `mod` modulus)
  Divide -> nonZeroDivisor (a / b)
  Remainder -> nonZeroDivisor (a `mod` b)
  Less -> Right (if a < b then 1 else 0)
  where
  nonZeroDivisor result = if b == 0 then Left DivisionByZero else Right result

type Machine = { environment :: Environment, printed :: Array Int }

runProgram :: String -> Either Failure (Array Int)
runProgram source = _.printed <$> foldM runStatement { environment: Map.empty, printed: [] } statements
  where
  statements = String.split (Pattern ";") source

  runStatement machine text = parseStatement text >>= case _ of
    Assign target value -> evaluate machine.environment value <#> \result -> machine { environment = Map.insert target result machine.environment }
    Print value -> evaluate machine.environment value <#> \result -> machine { printed = Array.snoc machine.printed result }

------------------------------------------------------------------------------------------------
-- Summary

type Summary =
  { succeeded :: Int
  , parseFailures :: Int
  , unknownVariables :: Int
  , divisionsByZero :: Int
  , printedValues :: Int
  , checksum :: Int
  }

emptySummary :: Summary
emptySummary = { succeeded: 0, parseFailures: 0, unknownVariables: 0, divisionsByZero: 0, printedValues: 0, checksum: 0 }

recordOutcome :: Summary -> Either Failure (Array Int) -> Summary
recordOutcome summary = case _ of
  Right printed -> summary
    { succeeded = summary.succeeded + 1
    , printedValues = summary.printedValues + Array.length printed
    , checksum = foldl checksumStep summary.checksum printed
    }
  Left (ParseFailure position) -> summary { parseFailures = summary.parseFailures + 1, checksum = checksumStep summary.checksum position }
  Left (UnknownVariable _) -> summary { unknownVariables = summary.unknownVariables + 1 }
  Left DivisionByZero -> summary { divisionsByZero = summary.divisionsByZero + 1 }

------------------------------------------------------------------------------------------------
-- Generating programs

roll :: Int -> State Int Int
roll bound = state \seed -> do
  let drawn = draw bound seed
  drawn.value /\ drawn.seed

generateProgram :: State Int String
generateProgram = do
  initialisations <- traverse initialise (Array.range 0 5)
  statements <- sequence (Array.replicate 8 generateStatement)
  pure (String.joinWith "; " (initialisations <> statements))
  where
  initialise index = roll 100 <#> \value -> variableName index <> " = " <> show value

generateStatement :: State Int String
generateStatement = do
  kind <- roll 4
  target <- roll 6
  body <- generateExpression 3
  corruption <- roll 40
  let text = if kind == 0 then "print " <> body else variableName target <> " = " <> body
  pure (if corruption == 0 then text <> " )" else text)

generateExpression :: Int -> State Int String
generateExpression depth = do
  kind <- roll (if depth == 0 then 2 else 6)
  case kind of
    0 -> show <$> roll 100
    1 -> referencedVariable <$> roll 30
    5 -> do
      condition <- generateExpression (depth - 1)
      whenTrue <- generateExpression (depth - 1)
      whenFalse <- generateExpression (depth - 1)
      pure ("(" <> condition <> " ? " <> whenTrue <> " : " <> whenFalse <> ")")
    _ -> do
      operator <- roll 6
      left <- generateExpression (depth - 1)
      right <- generateExpression (depth - 1)
      parenthesise <- roll 2
      let text = left <> " " <> operatorText operator <> " " <> right
      pure (if operator == 5 || parenthesise == 0 then "(" <> text <> ")" else text)
  where
  operatorText operator = fromMaybe "+" (Array.index [ "+", "-", "*", "/", "%", "<" ] operator)

-- | Mostly one of the six assigned variables, now and then the never assigned `omega`.
referencedVariable :: Int -> String
referencedVariable pick = if pick == 0 then "omega" else variableName (pick `mod` 6)

variableName :: Int -> String
variableName index = fromMaybe "alpha" (Array.index [ "alpha", "beta", "gamma", "delta", "epsilon", "zeta" ] index)
