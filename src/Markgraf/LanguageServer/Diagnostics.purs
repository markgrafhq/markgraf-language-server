module Markgraf.LanguageServer.Diagnostics
  ( Diagnostic
  , Position
  , Range
  , diagnosticsFromSource
  , diagnosticsJson
  ) where

import Prelude

import Data.Array as Array
import Data.Char as Char
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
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

diagnosticsFromSource :: String -> Array Diagnostic
diagnosticsFromSource source = case runSurfaceParserDetailed source of
  Left failure -> [ diagnostic failure.msg failure.line failure.column 1 ]
  Right surface -> case toAnimation surface of
    Left failure -> [ semanticDiagnostic source failure.msg failure.line failure.column ]
    Right _ -> []


semanticDiagnostic :: String -> String -> Int -> Int -> Diagnostic
semanticDiagnostic source message line fallbackColumn =
  case unknownNodeRange source message line of
    Just range -> diagnostic message line range.column range.width
    Nothing -> diagnostic message line fallbackColumn 1


diagnostic :: String -> Int -> Int -> Int -> Diagnostic
diagnostic message line column width =
  { range:
      { start: { line: toLspIndex line, character: toLspIndex column }
      , end: { line: toLspIndex line, character: toLspIndex column + max 1 width }
      }
  , severity: 1
  , source: "markgraf"
  , message
  }

unknownNodeRange :: String -> String -> Int -> Maybe { column :: Int, width :: Int }
unknownNodeRange source message line = do
  node <- unknownNode message
  lineText <- Array.index (String.split (String.Pattern "\n") source) (toLspIndex line)
  column <- tokenIndexOf node lineText
  pure { column: column + 1, width: CodeUnits.length node }


unknownNode :: String -> Maybe String
unknownNode message = do
  suffix <- Array.index (String.split (String.Pattern ": unknown node ") message) 1
  Array.index (String.split (String.Pattern ", ") suffix) 0


tokenIndexOf :: String -> String -> Maybe Int
tokenIndexOf token text = go 0
  where
  go start = case CodeUnits.indexOf' (String.Pattern token) start text of
    Nothing -> Nothing
    Just index | isTokenAt index -> Just index
    Just index -> go (index + 1)

  isTokenAt index =
    not (isIdentifierCharacterAt (index - 1))
      && not (isIdentifierCharacterAt (index + CodeUnits.length token))

  isIdentifierCharacterAt index = case CodeUnits.charAt index text of
    Nothing -> false
    Just char -> isIdentifierCharacter char


isIdentifierCharacter :: Char -> Boolean
isIdentifierCharacter char =
  isBetween 'a' 'z' char
    || isBetween 'A' 'Z' char
    || isBetween '0' '9' char
    || char == '_'
    || char == '-'


isBetween :: Char -> Char -> Char -> Boolean
isBetween low high char =
  Char.toCharCode low <= Char.toCharCode char
    && Char.toCharCode char <= Char.toCharCode high


diagnosticsJson :: String -> String
diagnosticsJson source = "[" <> String.joinWith "," (map diagnosticJson (diagnosticsFromSource source)) <> "]"


diagnosticJson :: Diagnostic -> String
diagnosticJson item =
  "{\"range\":" <> rangeJson item.range
    <> ",\"severity\":" <> show item.severity
    <> ",\"source\":\"" <> escapeJson item.source <> "\""
    <> ",\"message\":\"" <> escapeJson item.message <> "\"}"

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
