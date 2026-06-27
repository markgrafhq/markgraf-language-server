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

diagnosticsFromSource :: String -> Array Diagnostic
diagnosticsFromSource source = case runSurfaceParserDetailed source of
  Right _ -> []
  Left failure ->
    [ { range:
          { start: { line: toLspIndex failure.line, character: toLspIndex failure.column }
          , end: { line: toLspIndex failure.line, character: toLspIndex failure.column + 1 }
          }
      , severity: 1
      , source: "markgraf"
      , message: failure.msg
      }
    ]

diagnosticsJson :: String -> String
diagnosticsJson source = "[" <> String.joinWith "," (map diagnosticJson (diagnosticsFromSource source)) <> "]"


diagnosticJson :: Diagnostic -> String
diagnosticJson diagnostic =
  "{\"range\":" <> rangeJson diagnostic.range
    <> ",\"severity\":" <> show diagnostic.severity
    <> ",\"source\":\"" <> escapeJson diagnostic.source <> "\""
    <> ",\"message\":\"" <> escapeJson diagnostic.message <> "\"}"

rangeJson :: Range -> String
rangeJson range =
  "{\"start\":" <> positionJson range.start
    <> ",\"end\":" <> positionJson range.end <> "}"

positionJson :: Position -> String
positionJson position =
  "{\"line\":" <> show position.line
    <> ",\"character\":" <> show position.character <> "}"

toLspIndex :: Int -> Int
toLspIndex n = max 0 (n - 1)

escapeJson :: String -> String
escapeJson =
  String.replaceAll (String.Pattern "\\") (String.Replacement "\\\\")
    >>> String.replaceAll (String.Pattern "\"") (String.Replacement "\\\"")
    >>> String.replaceAll (String.Pattern "\n") (String.Replacement "\\n")
    >>> String.replaceAll (String.Pattern "\r") (String.Replacement "\\r")
    >>> String.replaceAll (String.Pattern "\t") (String.Replacement "\\t")
