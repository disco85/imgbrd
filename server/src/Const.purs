{- |Global constants
-}

module Const where

import Net as Net


appName :: String
appName = "Image board Puretisan"


defaultWebPort :: Net.Port
defaultWebPort = Net.unsafePort 3030
