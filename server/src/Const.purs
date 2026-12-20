{- |Global constants
-}

module Const where

import Pathy.Name as PathyName
import Pathy as Pathy
import Net as Net
import Type.Proxy (Proxy(..))


appName :: String
appName = "Image board Puretisan"


-- |Default port of the Web frontend
defaultWebPort :: Net.Port
defaultWebPort = Net.unsafePort 3030


-- |Expected name of the configuration file
-- cfgFileName :: PathyName.Name Pathy.File
-- cfgFileName = PathyName.reflectName (Proxy :: Proxy "puretisan.json")
cfgFileName :: Pathy.RelFile
cfgFileName = Pathy.file (Proxy :: Proxy "puretisan.json")
