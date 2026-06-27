module Main where

import Prelude

import Effect (Effect)
import Markgraf.LanguageServer.Diagnostics (diagnosticsJson)
import Markgraf.LanguageServer.Server (startServer)

main :: Effect Unit
main = startServer diagnosticsJson
