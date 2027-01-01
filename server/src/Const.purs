{- |Global constants
-}

module Const where

import Pathy as Pathy
import Net as Net
import Type.Proxy (Proxy(..))


appName :: String
appName = "Image board Puretisan"


-- |Default port of the Web frontend
defaultWebPort :: Net.Port
defaultWebPort = Net.unsafePort 3030


-- |Expected name of the configuration file
cfgFileName :: Pathy.RelFile
cfgFileName = Pathy.file (Proxy :: Proxy "puretisan.json")


-- |Expected name of the SQLite3 DB file
sqliteFilename :: Pathy.RelFile
sqliteFilename = Pathy.file (Proxy :: Proxy "puretisan.sqlite3")
