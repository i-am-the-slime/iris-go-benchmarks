-- | Shell-style globs matched against many file paths by backtracking: `*` is any run of
-- | characters within one path segment, `?` any one character but `/`, and `[abc]` one of those.
module Holdout2.GlobMatcher (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, sum)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as String
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout2.Input (inputSize)
import Holdout2.Random (Drawn, draw, drawMany)

main :: Effect Unit
main = do
  pathCount <- inputSize 300000
  let paths = (drawMany pathCount randomPath 99).value <#> toCharArray
  let counts = globs <#> \glob -> glob /\ Array.length (Array.filter (matches (parseGlob glob)) paths)
  log ("paths " <> show pathCount)
  for_ counts \(glob /\ count) -> log (glob <> " " <> show count)
  log ("matches in all " <> show (sum (counts <#> \(_ /\ count) -> count)))
  where
  globs =
    [ "src/*.go"
    , "*/*.purs"
    , "*/*/*.js"
    , "?a*/*"
    , "*/*[ab]*[cd]*.txt"
    , "lib/*/*a*b*"
    , "*/*/*e?.md"
    , "test/*/*/*"
    , "*/[abc]*.*"
    , "*/*a*a*a*"
    , "[de]*/*/*"
    , "*/*/*/*.*s"
    ]

data Token
  = Literal Char
  | AnySingle
  | AnyRun
  | OneOf (Array Char)

parseGlob :: String -> Array Token
parseGlob glob = tokens (toCharArray glob)
  where
  tokens chars = case Array.uncons chars of
    Nothing -> []
    Just { head: '*', tail } -> Array.cons AnyRun (tokens tail)
    Just { head: '?', tail } -> Array.cons AnySingle (tokens tail)
    Just { head: '[', tail } -> do
      let members = Array.takeWhile (_ /= ']') tail
      Array.cons (OneOf members) (tokens (Array.drop (Array.length members + 1) tail))
    Just { head, tail } -> Array.cons (Literal head) (tokens tail)

-- | Whether the whole path matches, trying every length for each `*` from the shortest up.
matches :: Array Token -> Array Char -> Boolean
matches tokens path = matchFrom 0 0
  where
  matchFrom token position = case Array.index tokens token of
    Nothing -> position == Array.length path
    Just AnyRun -> matchFrom (token + 1) position || (withinSegment position && matchFrom token (position + 1))
    Just single -> case Array.index path position of
      Just char | accepts single char -> matchFrom (token + 1) (position + 1)
      _ -> false
  withinSegment position = maybe false (_ /= '/') (Array.index path position)

accepts :: Token -> Char -> Boolean
accepts token char = case token of
  Literal expected -> char == expected
  AnySingle -> char /= '/'
  OneOf members -> Array.elem char members
  AnyRun -> char /= '/'

------------------------------------------------------------------------------------------------
-- Random paths

-- | One to three directories, some of them well known, and a file with an extension.
randomPath :: Int -> Drawn String
randomPath seed = do
  let depth = draw 3 seed
  let directories = drawMany (depth.value + 1) directoryName depth.seed
  let name = word directories.seed
  let extension = draw (Array.length extensions) name.seed
  { value: String.joinWith "/" (Array.snoc directories.value (name.value <> "." <> extensionAt extension.value))
  , seed: extension.seed
  }
  where
  extensions = [ "go", "js", "md", "txt", "purs" ]
  extensionAt index = fromMaybe "" (Array.index extensions index)

directoryName :: Int -> Drawn String
directoryName seed = do
  let choice = draw 6 seed
  case Array.index wellKnown choice.value of
    Just known -> { value: known, seed: choice.seed }
    Nothing -> word choice.seed
  where
  wellKnown = [ "src", "lib", "test", "docs" ]

-- | One to six letters from `a` to `e`.
word :: Int -> Drawn String
word seed = do
  let size = draw 6 seed
  let letters = drawMany (size.value + 1) (draw 5) size.seed
  { value: fromCharArray (letters.value <#> letterAt), seed: letters.seed }
  where
  letterAt index = fromMaybe 'a' (Array.index [ 'a', 'b', 'c', 'd', 'e' ] index)
