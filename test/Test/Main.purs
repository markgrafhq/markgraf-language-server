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

validSource :: String
validSource = "seed 1\nkeyframe first {\n  +node a \"A\"\n}\n"

invalidSource :: String
invalidSource = "seed 1\n  nope\n"

semanticInvalidSource :: String
semanticInvalidSource = "seed 1\nkeyframe first {\n  -node missing\n}\n"
