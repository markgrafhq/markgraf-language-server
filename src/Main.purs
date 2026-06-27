module Main where

import Prelude

import Effect (Effect)
import Markgraf.LanguageServer.Diagnostics (diagnosticsJson)

main :: Effect Unit
main = startServerImpl diagnosticsJson

foreign import startServerImpl :: (String -> String) -> Effect Unit
