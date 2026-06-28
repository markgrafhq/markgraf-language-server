module Test.Main where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Aff (launchAff_)
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)
import Markgraf.LanguageServer.Diagnostics (diagnosticsFromSource)

main :: Effect Unit
main = launchAff_ $ runSpec [ consoleReporter ] do
  describe "markgraf diagnostics" do
    it "emits no diagnostics for valid markgraf" do
      diagnosticsFromSource validSource `shouldEqual` []

    it "emits parser diagnostics with zero-based LSP positions" do
      let diagnostics = diagnosticsFromSource invalidSource
      Array.length diagnostics `shouldEqual` 1
      map _.range.start diagnostics `shouldEqual` [ { line: 1, character: 2 } ]

    it "emits semantic diagnostics with source positions" do
      let diagnostics = diagnosticsFromSource semanticInvalidSource
      Array.length diagnostics `shouldEqual` 1
      map _.range.start diagnostics `shouldEqual` [ { line: 2, character: 2 } ]

    it "squiggles the unknown edge endpoint" do
      let diagnostics = diagnosticsFromSource unknownEdgeEndpointSource
      Array.length diagnostics `shouldEqual` 1
      map _.range diagnostics `shouldEqual`
        [ { start: { line: 3, character: 10 }, end: { line: 3, character: 11 } } ]

    it "does not match unknown node names inside keywords" do
      let diagnostics = diagnosticsFromSource unknownSingleLetterEndpointSource
      Array.length diagnostics `shouldEqual` 1
      map _.range diagnostics `shouldEqual`
        [ { start: { line: 3, character: 12 }, end: { line: 3, character: 13 } } ]

validSource :: String
validSource = "seed 1\nkeyframe first {\n  +node a \"A\"\n}\n"

invalidSource :: String
invalidSource = "seed 1\n  nope\n"

semanticInvalidSource :: String
semanticInvalidSource = "seed 1\nkeyframe first {\n  -node missing\n}\n"

unknownEdgeEndpointSource :: String
unknownEdgeEndpointSource = "seed 1\nkeyframe first {\n  +node a \"A\"\n  +edge a b\n}\n"

unknownSingleLetterEndpointSource :: String
unknownSingleLetterEndpointSource = "seed 1\nkeyframe first {\n  +node api \"API\"\n  +edge api d\n}\n"
