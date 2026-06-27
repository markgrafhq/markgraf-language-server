module Markgraf.LanguageServer.Server
  ( startServer
  ) where

import Prelude

import Effect (Effect)
import Effect.Uncurried (EffectFn1, runEffectFn1)

startServer :: (String -> String) -> Effect Unit
startServer = runEffectFn1 startServerImpl

foreign import startServerImpl :: EffectFn1 (String -> String) Unit
