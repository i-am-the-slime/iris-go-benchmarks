-- | 253. Meeting Rooms II — sweep the sorted start times against the sorted end times.
module LC.MeetingRooms (main, roomsNeeded, Meeting(..)) where

import Prelude

import Data.Array as Array
import Data.Array.Indexed (Indexed, at, first, next, sameLength)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  cases <- inputSize 20
  let roomsPerCase = Array.range 1 cases <#> \caseNumber -> roomsNeeded (randomMeetings caseNumber)
  log (show (foldl checksumStep 0 roomsPerCase))

newtype Meeting = Meeting { start :: Int, end :: Int }

-- | A meeting needs a new room unless the earliest still-running meeting has ended.
roomsNeeded :: Array Meeting -> Int
roomsNeeded meetings = fromMaybe 0 (sameLength startTimes endTimes sweep)
  where
  startTimes = Array.sort (meetings <#> \(Meeting { start }) -> start)
  endTimes = Array.sort (meetings <#> \(Meeting { end }) -> end)

sweep :: forall s. Indexed s Int -> Indexed s Int -> Int
sweep starts ends = case first ends of
  Nothing -> 0
  Just earliestEnd -> (foldl admit { rooms: 0, earliestEnd } starts).rooms
  where
  admit { rooms, earliestEnd } start
    | start < at earliestEnd ends = { rooms: rooms + 1, earliestEnd }
    | otherwise = { rooms, earliestEnd: fromMaybe earliestEnd (next earliestEnd ends) }

-- | 200 000 meetings starting anywhere in the first ten million minutes, each up to 10 000 minutes long.
randomMeetings :: Int -> Array Meeting
randomMeetings seed = Array.zipWith meeting (randomInts seed 200000 10000000) (randomInts (seed + 1000) 200000 10000)
  where
  meeting start duration = Meeting { start, end: start + 1 + duration }
