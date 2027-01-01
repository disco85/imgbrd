module Cfg
  ( Cfg(..)
  , readCfg
  , writeCfg
  , writeDefaultCfg
  , Error(..)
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
import Effect.Class (liftEffect)
import Node.Encoding (Encoding(..))
import Node.FS.Aff as FSAff
import Node.FS.Sync as FSSync-- (exists)
import Common as Common
import Const as Const
import Net as Net
import Db as Db


data Error
  = ReadError String
  | WriteError String
  | DecodeError String

instance Show Error where
  show (ReadError s) = "ReadError: " <> s
  show (WriteError s) = "WriteError: " <> s
  show (DecodeError s) = "DecodeError: " <> s


newtype Cfg = Cfg
  {
    antiDdos :: AntiDdos.Options
  , webPort  :: Net.Port
  , db       :: Db.DbOptions
  }

derive newtype instance Show Cfg
derive newtype instance JSON.ReadForeign Cfg
derive newtype instance JSON.WriteForeign Cfg
derive instance Newtype Cfg _

instance Common.Default Cfg where
  def = Cfg
    { antiDdos: Common.def
    , webPort: Const.defaultWebPort
    , db: Common.def
    }

readCfg :: Common.AppResourcePath -> ExceptT Error Aff Cfg
readCfg cfgFilePath = do
  readResult <- lift
    $ try
    $ FSAff.readTextFile UTF8
    $ Common.showPath cfgFilePath

  buf <- case readResult of
    Left err -> throwError $ ReadError $ message err
    Right buf' -> pure buf'

  case JSON.readJSON buf of
    Left err -> throwError $ DecodeError $ show err
    Right cfg ->
      pure cfg


writeCfg :: Cfg -> Common.AppResourcePath -> ExceptT Error Aff Unit
writeCfg cfg cfgFilePath = do
  writeResult <-
    lift
    -- `try` turns exceptions into `Either <SomeException> a`,
    -- I analyze this Either in `case ...` converting the
    -- exception into string with `message`:
    $ try
    $ FSAff.writeTextFile UTF8
        (Common.showPath cfgFilePath)
        (JSON.writeJSON cfg)

  case writeResult of
    Left err -> throwError $ WriteError $ message err
    Right _ -> pure unit


-- |Writes the default config file but if such file already exists,
-- |raises `WriteError`
writeDefaultCfg :: Common.AppResourcePath -> ExceptT Error Aff Unit
writeDefaultCfg cfgFilePath = do
  let sCfgFilePath = Common.showPath cfgFilePath

  cfgExists <- liftEffect $ FSSync.exists sCfgFilePath

  when cfgExists $
    throwError $ WriteError $
      "Configuration file "
        <> sCfgFilePath
        <> " already exists in this directory"

  writeCfg Common.def cfgFilePath
