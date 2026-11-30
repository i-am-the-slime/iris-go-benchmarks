-- | A small Markdown dialect: headings, bullet lists and paragraphs with *emphasis*,
-- | **strong**, `code` and [links](url), tokenized and rendered to HTML.
module Holdout4.MarkdownRender (main) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap, foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (checksumString, randomRows)

data Inline
  = Text String
  | Emphasis String
  | Strong String
  | Code String
  | Link String String

data Block
  = Heading Int (Array Inline)
  | BulletList (Array (Array Inline))
  | Paragraph (Array Inline)

data Line
  = HeadingLine Int String
  | BulletLine String
  | TextLine String
  | BlankLine

class Render a where
  render :: a -> String

instance Render Inline where
  render = case _ of
    Text text -> escape text
    Emphasis text -> "<em>" <> escape text <> "</em>"
    Strong text -> "<strong>" <> escape text <> "</strong>"
    Code text -> "<code>" <> escape text <> "</code>"
    Link text url -> "<a href=\"" <> escape url <> "\">" <> escape text <> "</a>"

instance Render Block where
  render = case _ of
    Heading level inlines -> "<h" <> show level <> ">" <> foldMap render inlines <> "</h" <> show level <> ">"
    BulletList items -> "<ul>" <> foldMap (\item -> "<li>" <> foldMap render item <> "</li>") items <> "</ul>"
    Paragraph inlines -> "<p>" <> foldMap render inlines <> "</p>"

main :: Effect Unit
main = do
  lineCount <- inputSize 250000
  let blocks = parseDocument (document lineCount)
  let html = String.joinWith "\n" (blocks <#> render)
  let counts = foldl countBlock { headings: 0, lists: 0, items: 0, paragraphs: 0, inlines: 0 } blocks
  log ("lines: " <> show lineCount)
  log ("headings: " <> show counts.headings)
  log ("lists: " <> show counts.lists <> " with " <> show counts.items <> " items")
  log ("paragraphs: " <> show counts.paragraphs)
  log ("inline elements: " <> show counts.inlines)
  log ("html length: " <> show (String.length html))
  log ("html checksum: " <> show (checksumString html))
  where
  countBlock counts = case _ of
    Heading _ inlines -> counts { headings = counts.headings + 1, inlines = counts.inlines + Array.length inlines }
    BulletList items -> counts { lists = counts.lists + 1, items = counts.items + Array.length items, inlines = counts.inlines + Array.length (Array.concat items) }
    Paragraph inlines -> counts { paragraphs = counts.paragraphs + 1, inlines = counts.inlines + Array.length inlines }

------------------------------------------------------------------------------------------------
-- Blocks

parseDocument :: String -> Array Block
parseDocument source = Array.groupBy sameBlock (classify <$> String.split (Pattern "\n") source) >>= toBlock
  where
  sameBlock (BulletLine _) (BulletLine _) = true
  sameBlock (TextLine _) (TextLine _) = true
  sameBlock _ _ = false

  toBlock group = case NonEmptyArray.head group of
    HeadingLine level text -> [ Heading level (parseInlines text) ]
    BulletLine _ -> [ BulletList (NonEmptyArray.toArray group <#> lineText <#> parseInlines) ]
    TextLine _ -> [ Paragraph (parseInlines (String.joinWith " " (NonEmptyArray.toArray group <#> lineText))) ]
    BlankLine -> []

  lineText = case _ of
    HeadingLine _ text -> text
    BulletLine text -> text
    TextLine text -> text
    BlankLine -> ""

classify :: String -> Line
classify line
  | String.null line = BlankLine
  | Just text <- String.stripPrefix (Pattern "- ") line = BulletLine text
  | Just _ <- String.stripPrefix (Pattern "#") line = do
      let level = String.length (CodeUnits.takeWhile (_ == '#') line)
      HeadingLine level (String.trim (String.drop level line))
  | otherwise = TextLine line

------------------------------------------------------------------------------------------------
-- Inlines

parseInlines :: String -> Array Inline
parseInlines source = scan 0 0 []
  where
  scan textStart at parsed
    | at >= CodeUnits.length source = flushText textStart at parsed
    | otherwise = case markupAt at of
        Just (inline /\ next) -> scan next next (Array.snoc (flushText textStart at parsed) inline)
        Nothing -> scan textStart (at + 1) parsed

  flushText from to parsed
    | to > from = Array.snoc parsed (Text (CodeUnits.slice from to source))
    | otherwise = parsed

  markupAt at = case CodeUnits.charAt at source of
    Just '*'
      | CodeUnits.charAt (at + 1) source == Just '*' -> closedBy "**" (at + 2) Strong
      | otherwise -> closedBy "*" (at + 1) Emphasis
    Just '`' -> closedBy "`" (at + 1) Code
    Just '[' -> link at
    _ -> Nothing

  closedBy marker from wrap = CodeUnits.indexOf' (Pattern marker) from source <#> \end ->
    wrap (CodeUnits.slice from end source) /\ (end + CodeUnits.length marker)

  link at = do
    middle <- CodeUnits.indexOf' (Pattern "](") (at + 1) source
    end <- CodeUnits.indexOf' (Pattern ")") (middle + 2) source
    pure (Link (CodeUnits.slice (at + 1) middle source) (CodeUnits.slice (middle + 2) end source) /\ (end + 1))

escape :: String -> String
escape = String.replaceAll (Pattern "&") (Replacement "&amp;")
  >>> String.replaceAll (Pattern "<") (Replacement "&lt;")
  >>> String.replaceAll (Pattern ">") (Replacement "&gt;")

------------------------------------------------------------------------------------------------
-- The document

document :: Int -> String
document lineCount = String.joinWith "\n" (randomRows 5 lineCount 4 1000000 <#> line)
  where
  line = case _ of
    [ kind, start, stride, style ]
      | kind `mod` 10 == 0 -> String.joinWith "" (Array.replicate (1 + start `mod` 3) "#") <> " " <> sentence 4 start stride style
      | kind `mod` 10 < 4 -> "- " <> sentence 6 start stride style
      | kind `mod` 10 < 9 -> sentence 10 start stride style
    _ -> ""

  sentence wordCount start stride style = String.joinWith " " (Array.range 0 (wordCount - 1) <#> \k -> decorate ((style + k) `mod` 13) (word (start + k * (1 + stride `mod` 17))))

  word n = fromMaybe "" (Array.index vocabulary (n `mod` Array.length vocabulary))

  decorate choice text = case choice of
    0 -> "*" <> text <> "*"
    1 -> "**" <> text <> "**"
    2 -> "`" <> text <> "`"
    3 -> "[" <> text <> "](https://example.org/" <> text <> ")"
    4 -> text <> " & co"
    5 -> "a<" <> text <> ">b"
    6 -> "*" <> text
    _ -> text

  vocabulary =
    [ "river", "lantern", "copper", "meadow", "signal", "harbor", "quiet", "engine", "ember", "velvet"
    , "orbit", "thistle", "granite", "willow", "falcon", "pixel", "saddle", "cobalt", "tundra", "marble"
    , "juniper", "anchor", "breeze", "cinder", "dune", "fable", "glacier", "hollow", "ivory", "jasper"
    , "kettle", "lumen", "mosaic", "nectar", "opal", "prairie", "quartz", "ripple", "sparrow", "timber"
    ]
