module Test.Main where

import Prelude

import Effect (Effect)
-- import Effect.Class.Console (log)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.AntiDdosSpec as AntiDdosSpec
import Test.Spec.Runner.Node (runSpecAndExitProcess)


main :: Effect Unit
main =
  runSpecAndExitProcess
    [ consoleReporter ]
    AntiDdosSpec.spec
    -- Other.spec

  -- log "🍕"
  -- log "You should add some tests."
