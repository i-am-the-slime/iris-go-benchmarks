-- | A small image pipeline over a greyscale picture kept as an `Array Int`: two box blurs, then
-- | Sobel edge detection, then a count of strong edges and a brightness histogram.
module Holdout3.ImageFilter (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Maybe (fromMaybe)
import Data.Ord (abs)
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  side <- inputSize 2600
  let picture = generatePicture side
  let edges = picture # boxBlur # boxBlur # sobel
  log ("pixels: " <> show (Array.length edges.pixels))
  log ("strong edges: " <> show (Array.length (Array.filter (_ > 64) edges.pixels)))
  log ("histogram: " <> show (histogram edges))
  log ("brightness: " <> show (sum edges.pixels))
  log ("checksum: " <> show (foldl checksumStep 0 edges.pixels))

type Image = { width :: Int, height :: Int, pixels :: Array Int }

type Position = { x :: Int, y :: Int }

-- | The pixel at a position, with positions off the picture taken from its nearest edge.
pixelAt :: Image -> Position -> Int
pixelAt image { x, y } = fromMaybe 0 (Array.index image.pixels (clampedY * image.width + clampedX))
  where
  clampedX = clamp 0 (image.width - 1) x
  clampedY = clamp 0 (image.height - 1) y

positionOf :: Image -> Int -> Position
positionOf image index = { x: index `mod` image.width, y: index / image.width }

-- | Replaces every pixel by what the kernel makes of its neighbourhood.
convolve :: (Image -> Position -> Int) -> Image -> Image
convolve pixelFrom image = image { pixels = Array.mapWithIndex (\index _ -> pixelFrom image (positionOf image index)) image.pixels }

type Weight = { dx :: Int, dy :: Int, weight :: Int }

weighted :: Array Weight -> Image -> Position -> Int
weighted kernel image { x, y } = foldl (\total { dx, dy, weight } -> total + weight * pixelAt image { x: x + dx, y: y + dy }) 0 kernel

boxBlur :: Image -> Image
boxBlur = convolve \image position -> weighted boxKernel image position / 9
  where
  boxKernel = do
    dy <- [ -1, 0, 1 ]
    dx <- [ -1, 0, 1 ]
    pure { dx, dy, weight: 1 }

sobel :: Image -> Image
sobel = convolve \image position -> min 255 (abs (weighted horizontal image position) + abs (weighted vertical image position))
  where
  horizontal =
    [ { dx: -1, dy: -1, weight: -1 }, { dx: 1, dy: -1, weight: 1 }
    , { dx: -1, dy: 0, weight: -2 }, { dx: 1, dy: 0, weight: 2 }
    , { dx: -1, dy: 1, weight: -1 }, { dx: 1, dy: 1, weight: 1 }
    ]
  vertical =
    [ { dx: -1, dy: -1, weight: -1 }, { dx: 0, dy: -1, weight: -2 }, { dx: 1, dy: -1, weight: -1 }
    , { dx: -1, dy: 1, weight: 1 }, { dx: 0, dy: 1, weight: 2 }, { dx: 1, dy: 1, weight: 1 }
    ]

-- | How many pixels fall into each of sixteen brightness bands.
histogram :: Image -> Array Int
histogram image = Array.range 0 15 <#> \band -> Array.length (Array.filter (\pixel -> pixel / 16 == band) image.pixels)

-- | Diagonal stripes with some noise on top, so that there are edges to find.
generatePicture :: Int -> Image
generatePicture side = { width: side, height: side, pixels: Array.mapWithIndex shade noise }
  where
  noise = randomInts 99 (side * side) 48
  shade index grain = do
    let x = index `mod` side
    let y = index / side
    ((x * 7 + y * 13) `mod` 256 + grain) `mod` 256
