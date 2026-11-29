-- | Regular-expression matching with Brzozowski derivatives: a string matches when the
-- | expression left after taking the derivative by each of its characters accepts the empty
-- | string. Smart constructors keep the derivatives small, with alternatives held in a `Set`.
module Holdout3.RegexDerivatives (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (any, foldl, for_)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  inputCount <- inputSize 20000
  let inputs = generateInputs inputCount
  let counts = patterns <#> \{ name, regex } -> { name, matching: Array.length (Array.filter (matches regex) inputs) }
  log ("inputs: " <> show inputCount)
  log ("characters: " <> show (foldl (\total input -> total + String.length input) 0 inputs))
  for_ counts \count -> log (count.name <> ": " <> show count.matching)
  log ("checksum: " <> show (foldl checksumStep 0 (counts <#> _.matching)))

------------------------------------------------------------------------------------------------
-- Expressions

data Regex
  = Never
  | Empty
  | Literal Char
  | AnyChar
  | Sequence Regex Regex
  | Choice (Set Regex)
  | Repeat Regex

derive instance Eq Regex
derive instance Ord Regex

sequence :: Regex -> Regex -> Regex
sequence first second = case first, second of
  Never, _ -> Never
  _, Never -> Never
  Empty, _ -> second
  _, Empty -> first
  _, _ -> Sequence first second

-- | One of several expressions, with nested choices flattened, duplicates merged and
-- | impossible alternatives dropped.
choice :: Array Regex -> Regex
choice alternatives = case Set.toUnfoldable flattened :: Array Regex of
  [] -> Never
  [ only ] -> only
  _ -> Choice flattened
  where
  flattened = Set.fromFoldable (Array.concatMap alternativesOf alternatives)
  alternativesOf = case _ of
    Choice inner -> Set.toUnfoldable inner
    Never -> []
    regex -> [ regex ]

repeat :: Regex -> Regex
repeat = case _ of
  Never -> Empty
  Empty -> Empty
  Repeat inner -> Repeat inner
  regex -> Repeat regex

acceptsEmpty :: Regex -> Boolean
acceptsEmpty = case _ of
  Never -> false
  Empty -> true
  Literal _ -> false
  AnyChar -> false
  Sequence first second -> acceptsEmpty first && acceptsEmpty second
  Choice alternatives -> any acceptsEmpty alternatives
  Repeat _ -> true

-- | What is left of an expression once it has consumed one character.
derivative :: Char -> Regex -> Regex
derivative character = case _ of
  Never -> Never
  Empty -> Never
  Literal expected -> if expected == character then Empty else Never
  AnyChar -> Empty
  Sequence first second -> do
    let consumedByFirst = sequence (derivative character first) second
    if acceptsEmpty first then choice [ consumedByFirst, derivative character second ] else consumedByFirst
  Choice alternatives -> choice (Set.toUnfoldable alternatives <#> derivative character)
  Repeat inner -> sequence (derivative character inner) (Repeat inner)

matches :: Regex -> String -> Boolean
matches regex input = acceptsEmpty (foldl (flip derivative) regex (CodeUnits.toCharArray input))

------------------------------------------------------------------------------------------------
-- Patterns

text :: String -> Regex
text = CodeUnits.toCharArray >>> foldl (\regex character -> sequence regex (Literal character)) Empty

anything :: Regex
anything = repeat AnyChar

sequenceOf :: Array Regex -> Regex
sequenceOf = foldl sequence Empty

patterns :: Array { name :: String, regex :: Regex }
patterns =
  [ { name: "ab-or-c repeated", regex: repeat (choice [ text "ab", text "c" ]) }
  , { name: "ends in abb", regex: sequence (repeat (choice [ text "a", text "b" ])) (text "abb") }
  , { name: "contains abc", regex: sequenceOf [ anything, text "abc", anything ] }
  , { name: "a then c then b", regex: sequenceOf [ text "a", anything, text "c", anything, text "b" ] }
  , { name: "doubled letters", regex: repeat (choice [ text "aa", text "bb", text "cc" ]) }
  , { name: "a third from the end", regex: sequenceOf [ anything, text "a", AnyChar, AnyChar ] }
  , { name: "no cc", regex: sequence (repeat (choice [ text "a", text "b", sequence (text "c") (choice [ text "a", text "b" ]) ])) (choice [ Empty, text "c" ]) }
  , { name: "contains bab twice", regex: sequenceOf [ anything, text "bab", anything, text "bab", anything ] }
  ]

------------------------------------------------------------------------------------------------
-- Inputs

-- | Strings of eight to forty letters from `abc`, made mostly of a few favourite chunks so that
-- | every pattern matches something.
generateInputs :: Int -> Array String
generateInputs inputCount = Array.range 0 (inputCount - 1) <#> inputAt
  where
  numbers = randomInts 4711 (inputCount * 41) 1000

  numberAt index = fromMaybe 0 (Array.index numbers index)

  inputAt index = do
    let start = index * 41
    let pieceCount = 4 + numberAt start `mod` 17
    String.joinWith "" (Array.range 1 pieceCount <#> \offset -> piece (numberAt (start + offset)))

  piece number = fromMaybe "a" (Array.index chunks (number `mod` Array.length chunks))

  chunks = [ "a", "b", "c", "ab", "ba", "cc", "abb", "bab", "ca", "aa" ]
