-- | A second-order Markov chain over the words of a generated corpus: count which word follows
-- | each pair of words, then babble as many words as the corpus has by rolling for each next
-- | word in proportion to those counts.
module Holdout2.MarkovText (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits (charAt, fromCharArray)
import Data.Traversable (mapAccumL)
import Data.Tuple (snd)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout2.Input (inputSize)
import Holdout2.Random (Drawn, checksumStep, draw, drawMany)

main :: Effect Unit
main = do
  wordCount <- inputSize 450000
  let corpus = randomCorpus wordCount
  let chain = buildChain corpus
  let babbled = babble chain wordCount (firstPair corpus)
  log ("corpus " <> show wordCount <> " words, " <> show (Set.size (Set.fromFoldable corpus)) <> " distinct")
  log ("chain " <> show (Map.size chain) <> " pairs, " <> show (sum (chain <#> \followers -> Array.length followers.words)) <> " triples")
  log ("babbled " <> show (Array.length babbled) <> " words, length checksum " <> show (foldl checksumStep 0 (babbled <#> String.length)))
  log ("distinct pairs babbled " <> show (Set.size (Set.fromFoldable (Array.zip babbled (Array.drop 1 babbled)))))
  log ("most babbled " <> mostCommon babbled)
  where
  firstPair corpus = fromMaybe "" (Array.index corpus 0) /\ fromMaybe "" (Array.index corpus 1)

type Pair = String /\ String

-- | The words seen after a pair, each with how often, and how many there were in all.
type Followers = { total :: Int, words :: Array (String /\ Int) }

-- | The corpus is read as a ring, so that every pair has something after it.
buildChain :: Array String -> Map Pair Followers
buildChain corpus = counted <#> \counts -> { total: sum counts, words: Map.toUnfoldable counts }
  where
  ring = corpus <> Array.take 2 corpus
  triples = Array.zip (Array.zip ring (Array.drop 1 ring)) (Array.drop 2 ring)
  counted = foldl countTriple Map.empty triples
  countTriple chain (pair /\ next) = Map.alter (Just <<< Map.insertWith (+) next 1 <<< fromMaybe Map.empty) pair chain

babble :: Map Pair Followers -> Int -> Pair -> Array String
babble chain count start = (mapAccumL nextWord { pair: start, seed: 77 } (Array.replicate count unit)).value
  where
  nextWord state _ = do
    let followers = fromMaybe { total: 1, words: [] } (Map.lookup state.pair chain)
    let roll = draw followers.total state.seed
    let word = wordAt followers.words roll.value
    { accum: { pair: snd state.pair /\ word, seed: roll.seed }, value: word }

-- | The word a roll lands on, with each word taking up as many numbers as it was counted.
wordAt :: Array (String /\ Int) -> Int -> String
wordAt words = landOn 0
  where
  landOn index roll = case Array.index words index of
    Just (word /\ count)
      | roll < count -> word
      | otherwise -> landOn (index + 1) (roll - count)
    Nothing -> ""

-- | The word said most often, and of those the first in the alphabet.
mostCommon :: Array String -> String
mostCommon words = do
  let counts = foldl (\seen word -> Map.insertWith (+) word 1 seen) Map.empty words
  let best = foldl keepMore { word: "", count: 0 } (Map.toUnfoldable counts :: Array _)
  best.word <> " " <> show best.count
  where
  keepMore best (word /\ count) = if count > best.count then { word, count } else best

------------------------------------------------------------------------------------------------
-- A corpus

-- | Words from a vocabulary of 600, each chosen near a spot that the word before decides.
randomCorpus :: Int -> Array String
randomCorpus wordCount = (mapAccumL nextWord { previous: 0, seed: 1066 } (Array.replicate wordCount unit)).value
  where
  vocabulary = (drawMany 600 vocabularyWord 7).value
  nextWord state _ = do
    let spread = draw 64 state.seed
    let pick = draw (spread.value + 1) spread.seed
    let index = (state.previous * 17 + pick.value) `mod` 600
    { accum: { previous: index, seed: pick.seed }, value: fromMaybe "" (Array.index vocabulary index) }

-- | One to three syllables of a consonant and a vowel.
vocabularyWord :: Int -> Drawn String
vocabularyWord seed = do
  let syllableCount = draw 3 seed
  let syllables = drawMany (syllableCount.value + 1) syllable syllableCount.seed
  { value: String.joinWith "" syllables.value, seed: syllables.seed }
  where
  syllable current = do
    let consonant = draw 15 current
    let vowel = draw 5 consonant.seed
    { value: fromCharArray [ letterAt "bcdfghklmnprstv" consonant.value, letterAt "aeiou" vowel.value ], seed: vowel.seed }
  letterAt letters index = fromMaybe 'a' (charAt index letters)
