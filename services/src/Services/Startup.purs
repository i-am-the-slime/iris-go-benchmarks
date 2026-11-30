-- | A CLI with nearly nothing to do, for start-up time and binary size.
-- |
-- |   cli-startup --version | greet --name Ada | sum 1 2 3
module Services.Startup where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Newtype (un)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Console (error, log)
import Go.OS (Arg(..), ExitCode(..), args, exit)

main :: Effect Unit
main = do
  given <- args <#> map (un Arg)
  case Array.uncons given of
    Just { head: "--version" } -> log "svc 1.4.2"
    Just { head: "greet", tail } -> log ("Hello, " <> nameIn tail <> "!")
    Just { head: "sum", tail } -> case traverse Int.fromString tail of
      Just numbers -> log (show (sum numbers))
      Nothing -> error "not a number" *> exit (ExitCode 2)
    _ -> usage
  where
  nameIn = case _ of
    [ "--name", name ] -> name
    _ -> "stranger"
  usage = error "usage: cli-startup --version | greet --name NAME | sum N..." *> exit (ExitCode 2)
