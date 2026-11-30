-- | Walks a directory tree, keeps the files with the given extensions and at least a size, hashes
-- | their contents with SHA-256, and reports counts per extension, duplicates and the largest.
-- |
-- |   cli-tree-scan --root DIR [--ext .json,.md,.go] [--min-size 1024] [--top 15]
module Services.TreeScan where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (sum)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (un)
import Data.Ord (comparing)
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String as String
import Data.Traversable (for)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Go.Bytes (ByteCount(..))
import Go.FilePath (FilePath(..))
import Go.OS (Arg(..), ExitCode(..), args, entryIsDir, entryName, exit, readDir, readFileBytes, size, stat)
import Go.Path.Filepath as Filepath
import Services.LogStats (padLeft)
import Services.Sha256 (sha256Hex)

main :: Effect Unit
main = do
  options <- args <#> map (un Arg) >>> parseOptions
  tree <- walk options.root ""
  let wanted = tree.files # Array.filter (\path -> Array.elem (extensionOf path) options.extensions)
  sized <- for wanted \path -> stat (FilePath (options.root <> "/" <> path)) >>= orExit <#> \info -> { path, size: bytes (size info) }
  kept <- for (sized # Array.filter (_.size >>> (_ >= options.minSize))) \file -> do
    content <- readFileBytes (FilePath (options.root <> "/" <> file.path)) >>= orExit
    pure { path: file.path, size: file.size, hash: sha256Hex content }
  log (report options.top { scanned: Array.length tree.files, directories: tree.directories, kept })

type Options = { root :: String, extensions :: Array String, minSize :: Int, top :: Int }

parseOptions :: Array String -> Options
parseOptions = go { root: ".", extensions: [ ".json", ".md", ".go" ], minSize: 1024, top: 15 }
  where
  go options = case _ of
    [] -> options
    given -> case Array.take 2 given of
      [ "--root", path ] -> go options { root = path } (Array.drop 2 given)
      [ "--ext", list ] -> go options { extensions = String.split (Pattern ",") list } (Array.drop 2 given)
      [ "--min-size", count ] -> go options { minSize = fromMaybe options.minSize (Int.fromString count) } (Array.drop 2 given)
      [ "--top", count ] -> go options { top = fromMaybe options.top (Int.fromString count) } (Array.drop 2 given)
      _ -> go options (Array.drop 1 given)

-- | Every file under the directory, as paths relative to the root, and how many directories.
walk :: String -> String -> Effect { files :: Array String, directories :: Int }
walk root relative = do
  entries <- readDir (FilePath (joined root relative)) >>= orExit
  found <- for entries \entry -> do
    let path = joined relative (un FilePath (entryName entry))
    if entryIsDir entry then walk root path <#> \below -> below { directories = below.directories + 1 }
    else pure { files: [ path ], directories: 0 }
  pure { files: Array.concatMap _.files found, directories: sum (found <#> _.directories) }
  where
  joined "" name = name
  joined parent name = parent <> "/" <> name

type Found = { path :: String, size :: Int, hash :: String }

report :: Int -> { scanned :: Int, directories :: Int, kept :: Array Found } -> String
report top { scanned, directories, kept } = String.joinWith "\n"
  ( [ "scanned " <> show scanned <> " files in " <> show directories <> " directories"
    , "matched " <> show (Array.length kept) <> " files, " <> show (sum (kept <#> _.size)) <> " bytes"
    , "distinct contents " <> show distinct <> ", duplicated files " <> show (Array.length kept - distinct)
    , "by extension"
    ]
      <> (Map.toUnfoldable byExtension <#> \(extension /\ totals) -> "  " <> padRight 6 extension <> " " <> padLeft 7 (show totals.files) <> " files " <> padLeft 12 (show totals.bytes) <> " bytes")
      <> [ "largest" ]
      <> (largest <#> \file -> "  " <> padLeft 8 (show file.size) <> "  " <> String.take 12 file.hash <> "  " <> file.path)
  )
  where
  distinct = Set.size (Set.fromFoldable (kept <#> _.hash))
  byExtension = Map.fromFoldableWith add (kept <#> \file -> extensionOf file.path /\ { files: 1, bytes: file.size })
  add a b = { files: a.files + b.files, bytes: a.bytes + b.bytes }
  largest = kept # Array.sortBy (comparing (negate <<< _.size) <> comparing _.path) # Array.take top

extensionOf :: String -> String
extensionOf path = Filepath.ext (FilePath path) # un Filepath.Extension

bytes :: ByteCount -> Int
bytes (ByteCount count) = Int.round count

padRight :: Int -> String -> String
padRight width text = text <> String.joinWith "" (Array.replicate (width - String.length text) " ")

orExit :: forall error a. Show error => Either error a -> Effect a
orExit = either (\error -> log (show error) *> exit (ExitCode 1)) pure
