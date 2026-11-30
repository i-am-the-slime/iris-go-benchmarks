-- | Runs `echo line N` many times, one after the other, and reports what came back.
-- |
-- |   cli-exec [--count 500]
module Services.Exec where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Int as Int
import Data.Maybe (fromMaybe)
import Data.Newtype (un)
import Data.String as String
import Data.Traversable (for)
import Effect (Effect)
import Effect.Console (log)
import Go.OS (Arg(..), args)
import Go.OS.Exec (Program(..), command, run)
import Services.LogStats (orExit)

main :: Effect Unit
main = do
  given <- args <#> map (un Arg)
  let count = case given of
        [ "--count", number ] -> fromMaybe 500 (Int.fromString number)
        _ -> 500
  outputs <- for (Array.range 1 count) \number ->
    run (command (Program "echo") [ Arg "line", Arg (show number) ]) >>= orExit show <#> _.stdout >>> String.trim
  log ("ran " <> show (Array.length outputs) <> " commands, " <> show (sum (outputs <#> String.length)) <> " bytes of output")
  log ("first " <> show (fromMaybe "" (Array.head outputs)) <> ", last " <> show (fromMaybe "" (Array.last outputs)))
