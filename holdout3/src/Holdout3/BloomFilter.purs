-- | A Bloom filter over user names: the bit array is built in `ST` with `Data.Int.Bits`, then
-- | queried for members and strangers and checked against a `Data.Set` of the true members.
module Holdout3.BloomFilter (main) where

import Prelude

import Control.Monad.ST (ST, foreach, run)
import Data.Array as Array
import Data.Array.ST (STArray, withArray)
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Foldable (all, foldl, sum)
import Data.Int.Bits (shl, shr, (.&.), (.|.))
import Data.Maybe (fromMaybe)
import Data.Set as Set
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (randomInts)

main :: Effect Unit
main = do
  memberCount <- inputSize 800000
  let members = randomInts 1234 memberCount 4000000 <#> userName
  let strangers = randomInts 5678 memberCount 4000000 <#> userName
  let filter = buildFilter members
  let trueMembers = Set.fromFoldable members
  let answers = strangers <#> \name -> { maybeMember: mightContain filter name, member: Set.member name trueMembers }
  log ("members: " <> show (Set.size trueMembers))
  log ("bits set: " <> show (sum (filter.words <#> populationCount)))
  log ("members found: " <> show (Array.length (Array.filter (mightContain filter) members)))
  log ("queries: " <> show (Array.length strangers))
  log ("positives: " <> show (Array.length (Array.filter _.maybeMember answers)))
  log ("true positives: " <> show (Array.length (Array.filter (\answer -> answer.maybeMember && answer.member) answers)))
  log ("false positives: " <> show (Array.length (Array.filter (\answer -> answer.maybeMember && not answer.member) answers)))
  where
  userName number = "user-" <> show number

-- | Thirty-two bits in each word.
type BloomFilter = { words :: Array Int }

bitCount :: Int
bitCount = 4194304

probeCount :: Int
probeCount = 5

buildFilter :: Array String -> BloomFilter
buildFilter members = { words: run (withArray setAllProbes (Array.replicate (bitCount / 32) 0)) }
  where
  setAllProbes :: forall region. STArray region Int -> ST region Unit
  setAllProbes words = foreach members \member -> foreach (probes member) \bit ->
    void (STArray.modify (wordOf bit) (_ .|. maskOf bit) words)

mightContain :: BloomFilter -> String -> Boolean
mightContain filter name = all isSet (probes name)
  where
  isSet bit = (fromMaybe 0 (Array.index filter.words (wordOf bit)) .&. maskOf bit) /= 0

wordOf :: Int -> Int
wordOf bit = bit `shr` 5

maskOf :: Int -> Int
maskOf bit = 1 `shl` (bit .&. 31)

-- | The bits a name sets, by double hashing two polynomial hashes of its characters.
probes :: String -> Array Int
probes name = Array.range 0 (probeCount - 1) <#> \probe -> (first + probe * second) `mod` bitCount
  where
  codes = CodeUnits.toCharArray name <#> toCharCode
  first = polynomialHash 31 16777213 7 codes
  second = 1 + polynomialHash 37 16777199 11 codes `mod` (bitCount - 1)

polynomialHash :: Int -> Int -> Int -> Array Int -> Int
polynomialHash multiplier modulus start = foldl (\hash code -> (hash * multiplier + code) `mod` modulus) start

populationCount :: Int -> Int
populationCount word
  | word == 0 = 0
  | otherwise = 1 + populationCount (word .&. (word - 1))
