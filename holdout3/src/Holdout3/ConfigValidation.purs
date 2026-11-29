-- | Validates generated service configurations, collecting every problem rather than stopping at
-- | the first: field checks run applicatively in `V` with a `Variant` of error kinds, and a second
-- | pass checks that each valid service only depends on other valid services.
module Holdout3.ConfigValidation (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype, un)
import Data.Set (Set)
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Data.Tuple.Nested ((/\))
import Data.Validation.Semigroup (V, andThen, invalid, toEither)
import Data.Variant (Variant, inj, match)
import Data.Either (Either(..))
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, randomInts)
import Type.Proxy (Proxy(..))

main :: Effect Unit
main = do
  configCount <- inputSize 500000
  let rawConfigs = generateRawConfigs configCount
  let checked = rawConfigs <#> validateFields >>> toEither
  let validServices = Array.mapMaybe rightOrNothing checked
  let knownNames = Set.fromFoldable (validServices <#> _.name)
  let resolved = validServices <#> resolveDependencies knownNames >>> toEither
  let readyServices = Array.mapMaybe rightOrNothing resolved
  let allErrors = Array.concatMap leftOrEmpty checked <> Array.concatMap leftOrEmpty resolved
  let tally = foldl countError noErrors allErrors
  log ("configs: " <> show configCount)
  log ("valid fields: " <> show (Array.length validServices))
  log ("ready to deploy: " <> show (Array.length readyServices))
  log ("missing fields: " <> show tally.missingField)
  log ("not numbers: " <> show tally.notANumber)
  log ("out of range: " <> show tally.outOfRange)
  log ("bad names: " <> show tally.badName)
  log ("unknown dependencies: " <> show tally.unknownDependency)
  log ("checksum: " <> show (foldl checksumService 0 readyServices))
  where
  rightOrNothing = case _ of
    Right value -> Just value
    Left _ -> Nothing
  leftOrEmpty = case _ of
    Left errors -> errors
    Right _ -> []

------------------------------------------------------------------------------------------------
-- Configurations

newtype ServiceName = ServiceName String

derive instance Eq ServiceName
derive instance Ord ServiceName

newtype Port = Port Int

derive instance Newtype Port _

type ServiceConfig =
  { name :: ServiceName
  , port :: Port
  , replicas :: Int
  , memoryMegabytes :: Int
  , owner :: String
  , dependsOn :: Array ServiceName
  }

type RawConfig = Map String String

type ConfigError = Variant
  ( missingField :: String
  , notANumber :: { field :: String, text :: String }
  , outOfRange :: { field :: String, value :: Int }
  , badName :: String
  , unknownDependency :: { service :: ServiceName, dependency :: ServiceName }
  )

type Validated a = V (Array ConfigError) a

------------------------------------------------------------------------------------------------
-- Field checks

validateFields :: RawConfig -> Validated ServiceConfig
validateFields raw = ado
  name <- requiredField "name" raw `andThen` wellFormedName
  port <- numberField "port" raw `andThen` withinRange "port" 1 65535
  replicas <- numberField "replicas" raw `andThen` withinRange "replicas" 1 10
  memoryMegabytes <- numberField "memory" raw `andThen` withinRange "memory" 128 8192
  owner <- requiredField "owner" raw
  in
    { name: ServiceName name
    , port: Port port
    , replicas
    , memoryMegabytes
    , owner
    , dependsOn: dependencyList raw
    }

requiredField :: String -> RawConfig -> Validated String
requiredField field raw = maybe (problem $ inj (Proxy :: _ "missingField") field) pure (Map.lookup field raw)

numberField :: String -> RawConfig -> Validated Int
numberField field raw = requiredField field raw `andThen` \text ->
  maybe (problem $ inj (Proxy :: _ "notANumber") { field, text }) pure (Int.fromString text)

withinRange :: String -> Int -> Int -> Int -> Validated Int
withinRange field lowest highest value
  | value >= lowest && value <= highest = pure value
  | otherwise = problem $ inj (Proxy :: _ "outOfRange") { field, value }

wellFormedName :: String -> Validated String
wellFormedName name = case CodeUnits.uncons name of
  Just { head } | isLowercaseLetter head && Array.all allowedInName (CodeUnits.toCharArray name) -> pure name
  _ -> problem $ inj (Proxy :: _ "badName") name
  where
  isLowercaseLetter character = character >= 'a' && character <= 'z'
  allowedInName character = isLowercaseLetter character || (character >= '0' && character <= '9') || character == '-'

dependencyList :: RawConfig -> Array ServiceName
dependencyList raw = maybe [] splitNames (Map.lookup "depends-on" raw)
  where
  splitNames text = String.split (Pattern ",") text <#> ServiceName

problem :: forall a. ConfigError -> Validated a
problem error = invalid [ error ]

------------------------------------------------------------------------------------------------
-- Dependency check

resolveDependencies :: Set ServiceName -> ServiceConfig -> Validated ServiceConfig
resolveDependencies knownNames service = traverse known service.dependsOn $> service
  where
  known dependency
    | Set.member dependency knownNames = pure dependency
    | otherwise = problem $ inj (Proxy :: _ "unknownDependency") { service: service.name, dependency }

------------------------------------------------------------------------------------------------
-- Tallies

type Tally =
  { missingField :: Int
  , notANumber :: Int
  , outOfRange :: Int
  , badName :: Int
  , unknownDependency :: Int
  }

noErrors :: Tally
noErrors = { missingField: 0, notANumber: 0, outOfRange: 0, badName: 0, unknownDependency: 0 }

countError :: Tally -> ConfigError -> Tally
countError tally = match
  { missingField: \_ -> tally { missingField = tally.missingField + 1 }
  , notANumber: \_ -> tally { notANumber = tally.notANumber + 1 }
  , outOfRange: \_ -> tally { outOfRange = tally.outOfRange + 1 }
  , badName: \_ -> tally { badName = tally.badName + 1 }
  , unknownDependency: \_ -> tally { unknownDependency = tally.unknownDependency + 1 }
  }

checksumService :: Int -> ServiceConfig -> Int
checksumService checksum service = do
  let withPort = checksumStep checksum (un Port service.port * service.replicas)
  let withMemory = checksumStep withPort service.memoryMegabytes
  checksumStep withMemory (String.length service.owner + Array.length service.dependsOn)

------------------------------------------------------------------------------------------------
-- Generating raw configurations

-- | Every configuration is made from twelve random numbers, each deciding one thing about it.
generateRawConfigs :: Int -> Array RawConfig
generateRawConfigs configCount = Array.range 0 (configCount - 1) <#> rawConfig
  where
  numbers = randomInts 4242 (configCount * numbersPerConfig) 1000000
  numbersPerConfig = 12

  rawConfig index = case Array.slice (index * numbersPerConfig) ((index + 1) * numbersPerConfig) numbers of
    [ nameStyle, portStyle, port, replicas, memory, ownerStyle, team, dependencyCount, first, second, third, nameMissing ] ->
      Map.fromFoldable $ Array.catMaybes
        [ if nameMissing `mod` 100 == 0 then Nothing else Just ("name" /\ serviceName nameStyle index)
        , Just ("port" /\ portText portStyle port)
        , Just ("replicas" /\ show (replicas `mod` 12))
        , Just ("memory" /\ show (64 + memory `mod` 9000))
        , if ownerStyle `mod` 25 == 0 then Nothing else Just ("owner" /\ teamName team)
        , dependencies (dependencyCount `mod` 4) [ first, second, third ]
        ]
    _ -> Map.empty

  serviceName style index = if style `mod` 30 == 0 then "Svc_" <> show index else "svc-" <> show index

  portText style port = case style `mod` 20 of
    0 -> show (1 + port `mod` 65535) <> "x"
    1 -> show (65536 + port `mod` 1000)
    _ -> show (1 + port `mod` 65535)

  teamName team = case team `mod` 5 of
    0 -> "payments"
    1 -> "search"
    2 -> "platform"
    3 -> "growth"
    _ -> "identity"

  dependencies count candidates
    | count == 0 = Nothing
    | otherwise = Just ("depends-on" /\ String.joinWith "," (Array.take count candidates <#> dependencyName))

  dependencyName candidate = "svc-" <> show (candidate `mod` (configCount + configCount / 50))
