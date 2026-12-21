module Cfg
  ( Cfg(..)
  , readCfg
  , writeCfg
  , writeDefaultCfg
  , Error(..)
  , CfgPath
  ) where

import Prelude

import Control.Monad.Except (ExceptT, throwError, lift, runExceptT)
import Simple.JSON as JSON
import AntiDdos as AntiDdos
-- import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype)
import Data.Either (Either(..))
import Pathy (Abs, File, SandboxedPath)
import Effect.Aff (Aff, try)
-- import Effect.Class (liftEffect)
import Effect.Exception (message)
import Node.Encoding (Encoding(..))
import Node.FS.Aff as FS
import Common as Common
import Const as Const
import Net as Net


data Error
  = ReadError String
  | WriteError String
  | DecodeError String

instance Show Error where
  show (ReadError s) = "ReadError: " <> s
  show (WriteError s) = "WriteError: " <> s
  show (DecodeError s) = "DecodeError: " <> s


-- |Path to cfg file
type CfgPath = SandboxedPath Abs File


newtype Cfg = Cfg
  {
    antiDdos :: AntiDdos.Options
  , webPort  :: Net.Port
  }

derive newtype instance Show Cfg
derive newtype instance JSON.ReadForeign Cfg
derive newtype instance JSON.WriteForeign Cfg
derive instance Newtype Cfg _

instance Common.Default Cfg where
  def = Cfg
    { antiDdos: Common.def
    , webPort: Const.defaultWebPort
    }

readCfg :: CfgPath -> ExceptT Error Aff Cfg
readCfg cfgFilePath = do
  readResult <- lift
    $ try
    $ FS.readTextFile UTF8
    $ Common.showPath cfgFilePath

  buf <- case readResult of
    Left err -> throwError $ ReadError $ message err
    Right buf' -> pure buf'

  case JSON.readJSON buf of
    Left err -> throwError $ DecodeError $ show err
    Right cfg ->
      pure cfg


writeCfg :: Cfg -> CfgPath -> ExceptT Error Aff Unit
writeCfg cfg cfgFilePath = do
  writeResult <- lift
    $ try
    $ FS.writeTextFile UTF8
        (Common.showPath cfgFilePath)
        (JSON.writeJSON cfg)

  case writeResult of
    Left err -> throwError $ WriteError $ message err
    Right _ -> pure unit


writeDefaultCfg :: CfgPath -> ExceptT Error Aff Unit
writeDefaultCfg = writeCfg Common.def
