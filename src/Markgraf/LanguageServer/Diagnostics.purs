module Markgraf.LanguageServer.Diagnostics
  ( Diagnostic
  , Position
  , Range
  , diagnosticsFromSource
  , diagnosticsJson
  ) where

import Prelude

import Data.Either (Either(..))
import Data.String as String
import Markgraf.Animation.Surface (toAnimation)
import Markgraf.Animation.SurfaceText (runSurfaceParserDetailed)

-- LSP positions are zero-based.
type Position = { line :: Int, character :: Int }

type Range = { start :: Position, end :: Position }

type Diagnostic =
  { range :: Range
  , severity :: Int
  , source :: String
  , message :: String
  }

type SpannedError r =
  { msg :: String
  , line :: Int
  , column :: Int
  , endLine :: Int
  , endColumn :: Int
  | r
  }

diagnosticsFromSource :: String -> Array Diagnostic
diagnosticsFromSource source = case runSurfaceParserDetailed source of
  Left failure -> [ diagnosticFromSpanned failure ]
  Right surface -> case toAnimation surface of
    Left failure -> [ diagnosticFromSpanned failure ]
    Right _ -> []

diagnosticFromSpanned :: forall r. SpannedError r -> Diagnostic
diagnosticFromSpanned failure =
  { range: rangeFromSpanned failure
  , severity: 1
  , source: "markgraf"
  , message: failure.msg
  }

rangeFromSpanned :: forall r. SpannedError r -> Range
rangeFromSpanned failure =
  { start
  , end: endPosition start failure
  }
  where
  start = positionFromSource failure.line failure.column

endPosition :: forall r. Position -> SpannedError r -> Position
endPosition start failure =
  if sameLine && rawEnd.character <= start.character then
    rawEnd { character = start.character + 1 }
  else rawEnd
  where
  rawEnd = positionFromSource failure.endLine failure.endColumn
  sameLine = rawEnd.line == start.line

positionFromSource :: Int -> Int -> Position
positionFromSource line column =
  { line: toLspIndex line
  , character: toLspIndex column
  }

diagnosticsJson :: String -> String
diagnosticsJson source = "[" <> String.joinWith "," (map diagnosticJson (diagnosticsFromSource source)) <> "]"

diagnosticJson :: Diagnostic -> String
diagnosticJson item =
  "{\"range\":" <> rangeJson item.range
    <> ",\"severity\":"
    <> show item.severity
    <> ",\"source\":\""
    <> escapeJson item.source
    <> "\""
    <> ",\"message\":\""
    <> escapeJson item.message
    <> "\"}"

rangeJson :: Range -> String
rangeJson range =
  "{\"start\":" <> positionJson range.start
    <> ",\"end\":"
    <> positionJson range.end
    <> "}"

positionJson :: Position -> String
positionJson position =
  "{\"line\":" <> show position.line
    <> ",\"character\":"
    <> show position.character
    <> "}"

toLspIndex :: Int -> Int
toLspIndex n = max 0 (n - 1)

escapeJson :: String -> String
escapeJson =
  String.replaceAll (String.Pattern "\\") (String.Replacement "\\\\")
    >>> String.replaceAll (String.Pattern "\"") (String.Replacement "\\\"")
    >>> String.replaceAll (String.Pattern "\n") (String.Replacement "\\n")
    >>> String.replaceAll (String.Pattern "\r") (String.Replacement "\\r")
    >>> String.replaceAll (String.Pattern "\t") (String.Replacement "\\t")
