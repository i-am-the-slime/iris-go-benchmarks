-- | A meeting scheduler for one working week: everyone's busy times are kept as sorted, merged
-- | intervals in a `Data.Map`, and each meeting request is booked into the earliest slot during
-- | working hours when all its attendees are free.
module Holdout3.CalendarScheduler (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  requestCount <- inputSize 400000
  let calendars = initialCalendars
  let outcome = foldl schedule { calendars, booked: 0, unbookable: 0, bookedMinutes: 0, checksum: 0 } (generateRequests requestCount)
  log ("requests: " <> show requestCount)
  log ("booked: " <> show outcome.booked)
  log ("unbookable: " <> show outcome.unbookable)
  log ("booked minutes: " <> show outcome.bookedMinutes)
  log ("busy blocks: " <> show (sum (Map.values outcome.calendars <#> Array.length)))
  log ("busy minutes: " <> show (sum (Map.values outcome.calendars <#> totalMinutes)))
  log ("checksum: " <> show outcome.checksum)
  where
  totalMinutes intervals = sum (intervals <#> \interval -> interval.end - interval.start)

------------------------------------------------------------------------------------------------
-- Calendars

newtype PersonId = PersonId Int

derive instance Eq PersonId
derive instance Ord PersonId

-- | Minutes since Monday midnight; the end is not part of the interval.
type Interval = { start :: Int, end :: Int }

-- | Busy intervals, sorted and with no two touching or overlapping.
type Calendar = Array Interval

type Request = { attendees :: Array PersonId, duration :: Int }

type Outcome =
  { calendars :: Map PersonId Calendar
  , booked :: Int
  , unbookable :: Int
  , bookedMinutes :: Int
  , checksum :: Int
  }

peopleCount :: Int
peopleCount = 2000

minutesPerDay :: Int
minutesPerDay = 1440

workingDays :: Array Int
workingDays = Array.range 0 4

workingHours :: Int -> Interval
workingHours day = { start: day * minutesPerDay + 9 * 60, end: day * minutesPerDay + 17 * 60 }

-- | Sorted intervals with overlapping and touching neighbours joined together.
mergeSorted :: Array Interval -> Calendar
mergeSorted = foldl join []
  where
  join merged interval = case Array.unsnoc merged of
    Just { init, last } | interval.start <= last.end -> Array.snoc init last { end = max last.end interval.end }
    _ -> Array.snoc merged interval

addBusy :: Interval -> Calendar -> Calendar
addBusy interval calendar = mergeSorted (Array.insertBy (comparing _.start) interval calendar)

-- | The first start, during working hours, of a free stretch at least `duration` long.
earliestFree :: Int -> Calendar -> Maybe Int
earliestFree duration busy = Array.findMap freeDuring workingDays
  where
  freeDuring day = do
    let window = workingHours day
    let busyThatDay = Array.filter (\interval -> interval.end > window.start && interval.start < window.end) busy
    scan window busyThatDay 0 window.start

  scan window busyThatDay index cursor = case Array.index busyThatDay index of
    Nothing -> if window.end - cursor >= duration then Just cursor else Nothing
    Just interval
      | interval.start - cursor >= duration -> Just cursor
      | otherwise -> scan window busyThatDay (index + 1) (max cursor interval.end)

schedule :: Outcome -> Request -> Outcome
schedule outcome request = case earliestFree request.duration everyonesBusyTime of
  Just start -> do
    let meeting = { start, end: start + request.duration }
    outcome
      { calendars = foldl (\calendars person -> Map.alter (Just <<< addBusy meeting <<< fromMaybe []) person calendars) outcome.calendars request.attendees
      , booked = outcome.booked + 1
      , bookedMinutes = outcome.bookedMinutes + request.duration
      , checksum = checksumStep outcome.checksum (start `mod` 100000)
      }
  Nothing -> outcome { unbookable = outcome.unbookable + 1 }
  where
  everyonesBusyTime = mergeSorted (Array.sortBy (comparing _.start) (Array.concatMap calendarOf request.attendees))
  calendarOf person = fromMaybe [] (Map.lookup person outcome.calendars)

------------------------------------------------------------------------------------------------
-- Generating calendars and requests

-- | Everyone starts the week with twelve meetings on the half hour, half an hour to two hours long.
initialCalendars :: Map PersonId Calendar
initialCalendars = Map.fromFoldable (Array.range 0 (peopleCount - 1) <#> \person -> PersonId person /\ calendarOf person)
  where
  numbers = randomInts 1066 (peopleCount * 12 * 3) 1000

  numberAt index = fromMaybe 0 (Array.index numbers index)

  calendarOf person = mergeSorted (Array.sortBy (comparing _.start) (Array.range 0 11 <#> \meeting -> meetingAt ((person * 12 + meeting) * 3)))

  meetingAt start = do
    let day = numberAt start `mod` 5
    let begins = (workingHours day).start + (numberAt (start + 1) `mod` 16) * 30
    { start: begins, end: min (workingHours day).end (begins + 30 * (1 + numberAt (start + 2) `mod` 4)) }

-- | Requests for two to four people, half an hour to an hour and a half long.
generateRequests :: Int -> Array Request
generateRequests requestCount = Array.range 0 (requestCount - 1) <#> requestAt
  where
  numbers = randomInts 1492 (requestCount * 6) 1000000

  numberAt index = fromMaybe 0 (Array.index numbers index)

  requestAt index = do
    let start = index * 6
    let attendeeCount = 2 + numberAt start `mod` 3
    { attendees: Array.nub (Array.range 1 attendeeCount <#> \slot -> PersonId (numberAt (start + slot) `mod` peopleCount))
    , duration: 30 * (1 + numberAt (start + 5) `mod` 3)
    }
