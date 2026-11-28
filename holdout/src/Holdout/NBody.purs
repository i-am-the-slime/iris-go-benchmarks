-- | The outer planets around the sun: a symplectic Euler integration of their gravity, with the
-- | system's energy before and after as the check that it held together.
module Holdout.NBody (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Maybe (Maybe(..))
import Data.Number (pi, sqrt)
import Data.Number.Format (fixed, toStringWith)
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)

main :: Effect Unit
main = do
  steps <- inputSize 6000000
  let start = offsetMomentum solarSystem
  log (toStringWith (fixed 9) (energy start))
  log (toStringWith (fixed 9) (energy (foldl (\bodies _ -> advance 0.01 bodies) start (Array.replicate steps unit))))

type Body = { x :: Number, y :: Number, z :: Number, vx :: Number, vy :: Number, vz :: Number, mass :: Number }

-- | Every body is pulled by all the others, and then moves with its new velocity.
advance :: Number -> Array Body -> Array Body
advance dt bodies = Array.mapWithIndex pulledByTheOthers bodies <#> moved
  where
  pulledByTheOthers index body = foldlWithIndex (\otherIndex pulled other -> if otherIndex == index then pulled else pulledBy other pulled) body bodies

  pulledBy other body = do
    let dx = body.x - other.x
    let dy = body.y - other.y
    let dz = body.z - other.z
    let distanceSquared = dx * dx + dy * dy + dz * dz
    let magnitude = dt / (distanceSquared * sqrt distanceSquared)
    body { vx = body.vx - dx * other.mass * magnitude, vy = body.vy - dy * other.mass * magnitude, vz = body.vz - dz * other.mass * magnitude }

  moved body = body { x = body.x + dt * body.vx, y = body.y + dt * body.vy, z = body.z + dt * body.vz }

-- | Kinetic energy less the potential energy of every pair.
energy :: Array Body -> Number
energy bodies = foldlWithIndex (\index total body -> foldl (\sum other -> sum - potential body other) (total + kinetic body) (Array.drop (index + 1) bodies)) 0.0 bodies
  where
  kinetic body = 0.5 * body.mass * (body.vx * body.vx + body.vy * body.vy + body.vz * body.vz)
  potential body other = do
    let dx = body.x - other.x
    let dy = body.y - other.y
    let dz = body.z - other.z
    (body.mass * other.mass) / sqrt (dx * dx + dy * dy + dz * dz)

-- | Sets the sun moving so that the system's total momentum is zero.
offsetMomentum :: Array Body -> Array Body
offsetMomentum bodies = Array.modifyAt 0 (\sun -> sun { vx = -momentum.x / solarMass, vy = -momentum.y / solarMass, vz = -momentum.z / solarMass }) bodies # fromJustOr bodies
  where
  momentum = foldl (\sum body -> { x: sum.x + body.vx * body.mass, y: sum.y + body.vy * body.mass, z: sum.z + body.vz * body.mass }) { x: 0.0, y: 0.0, z: 0.0 } bodies
  fromJustOr fallback = case _ of
    Nothing -> fallback
    Just modified -> modified

solarMass :: Number
solarMass = 4.0 * pi * pi

daysPerYear :: Number
daysPerYear = 365.24

solarSystem :: Array Body
solarSystem =
  [ { x: 0.0, y: 0.0, z: 0.0, vx: 0.0, vy: 0.0, vz: 0.0, mass: solarMass }
  , planet
      { x: 4.84143144246472090, y: -1.16032004402742839, z: -1.03622044471123109e-1 }
      { vx: 1.66007664274403694e-3, vy: 7.69901118419740425e-3, vz: -6.90460016972063023e-5 }
      9.54791938424326609e-4
  , planet
      { x: 8.34336671824457987, y: 4.12479856412430479, z: -4.03523417114321381e-1 }
      { vx: -2.76742510726862411e-3, vy: 4.99852801234917238e-3, vz: 2.30417297573763929e-5 }
      2.85885980666130812e-4
  , planet
      { x: 1.28943695621391310e1, y: -1.51111514016986312e1, z: -2.23307578892655734e-1 }
      { vx: 2.96460137564761618e-3, vy: 2.37847173959480950e-3, vz: -2.96589568540237556e-5 }
      4.36624404335156298e-5
  , planet
      { x: 1.53796971148509165e1, y: -2.59193146099879641e1, z: 1.79258772950371181e-1 }
      { vx: 2.68067772490389322e-3, vy: 1.62824170038242295e-3, vz: -9.51592254519715870e-5 }
      5.15138902046611451e-5
  ]
  where
  planet position velocity mass =
    { x: position.x
    , y: position.y
    , z: position.z
    , vx: velocity.vx * daysPerYear
    , vy: velocity.vy * daysPerYear
    , vz: velocity.vz * daysPerYear
    , mass: mass * solarMass
    }
