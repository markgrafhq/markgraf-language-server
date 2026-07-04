module Test.Main where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Aff (launchAff_)
import Markgraf.LanguageServer.Diagnostics (diagnosticsFromSource)
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)

main :: Effect Unit
main = launchAff_ $ runSpec [ consoleReporter ] do
  describe "markgraf diagnostics" do
    it "emits no diagnostics for valid markgraf" do
      diagnosticsFromSource validSource `shouldEqual` []

    it "emits parser diagnostics with zero-based LSP ranges" do
      let diagnostics = diagnosticsFromSource invalidSource
      Array.length diagnostics `shouldEqual` 1
      map _.range diagnostics `shouldEqual`
        [ { start: { line: 1, character: 8 }, end: { line: 1, character: 9 } } ]

    it "emits migration diagnostics for legacy scene syntax" do
      let diagnostics = diagnosticsFromSource legacyFrameSource
      Array.length diagnostics `shouldEqual` 1
      map _.message diagnostics `shouldEqual` [ "Use `scene` instead of `keyframe`." ]
      map _.range diagnostics `shouldEqual`
        [ { start: { line: 0, character: 0 }, end: { line: 0, character: 1 } } ]

    it "emits semantic diagnostics with source ranges" do
      let diagnostics = diagnosticsFromSource semanticInvalidSource
      Array.length diagnostics `shouldEqual` 1
      map _.range diagnostics `shouldEqual`
        [ { start: { line: 2, character: 4 }, end: { line: 2, character: 7 } } ]

    it "squiggles the unknown edge endpoint" do
      let diagnostics = diagnosticsFromSource unknownEdgeEndpointSource
      Array.length diagnostics `shouldEqual` 1
      map _.range diagnostics `shouldEqual`
        [ { start: { line: 2, character: 11 }, end: { line: 2, character: 13 } } ]

    it "squiggles the unknown token endpoint" do
      let diagnostics = diagnosticsFromSource unknownTokenEndpointSource
      Array.length diagnostics `shouldEqual` 1
      map _.range diagnostics `shouldEqual`
        [ { start: { line: 4, character: 2 }, end: { line: 4, character: 3 } } ]

validSource :: String
validSource = "seed 1\nscene first {\n  + api: API\n}\n"

invalidSource :: String
invalidSource = "scene first {\n  + api - db\n}\n"

legacyFrameSource :: String
legacyFrameSource = "keyframe first {\n  + api: API\n}\n"

semanticInvalidSource :: String
semanticInvalidSource = "scene first {\n  + api: API\n  + api: Again\n}\n"

unknownEdgeEndpointSource :: String
unknownEdgeEndpointSource = "scene first {\n  + api: API\n  + api -> db\n}\n"

unknownTokenEndpointSource :: String
unknownTokenEndpointSource = "scene setup {\n  + api: API\n}\nscene move {\n  a ~> api\n}\n"
