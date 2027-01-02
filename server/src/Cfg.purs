module Cfg
  ( Cfg(..)
  , CfgRecord(..)
  , readCfg
  , class MonadWriteCfg
  , writeCfg
  , writeDefaultCfg
  , Error(..)
  ) where

import Prelude

import Control.Monad.Except
  ( ExceptT, throwError, lift, runExceptT, withExceptT
  , mapExceptT)
import Simple.JSON as JSON
import AntiDdos as AntiDdos
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype, modify)
import Data.Either (Either(..))
import Data.Bifunctor (lmap, rmap)
import Pathy (Abs, File, AbsDir, SandboxedPath, (</>))
import Effect (Effect)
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
  | ValidateError String

instance Show Error where
  show (ReadError s) = "ReadError: " <> s
  show (WriteError s) = "WriteError: " <> s
  show (DecodeError s) = "DecodeError: " <> s
  show (ValidateError s) = "ValidateError: " <> s


type CfgRecord db =
  {
    antiDdos :: AntiDdos.Options
  , webPort  :: Net.Port
  , db       :: db
  }


newtype RawCfg = RawCfg (CfgRecord (Maybe Db.RawDbOptions))
newtype Cfg = Cfg (CfgRecord Db.DbOptions)


derive newtype instance Show Cfg
derive newtype instance JSON.ReadForeign RawCfg
derive newtype instance JSON.WriteForeign Cfg
derive newtype instance JSON.WriteForeign RawCfg
derive instance Newtype Cfg _
derive instance Newtype RawCfg _

instance Common.Default Cfg where
  def = Cfg
    { antiDdos: Common.def
    , webPort: Const.defaultWebPort
    , db: Common.def
    }

defaultRawCfg :: Maybe AbsDir -> RawCfg
defaultRawCfg mbDir = RawCfg
  let
    file =
      maybe
        (Right Const.sqliteFilename)
        (\f -> Left $ f </> Const.sqliteFilename)
        mbDir
  in
    { antiDdos: Common.def
    , webPort: Const.defaultWebPort
    , db: Just $ Db.SQLiteBackend
        $ Db.SQLiteFileOptions
            { file: Common.SomeJson file
            }
    }

instance Common.Default RawCfg where
  def = defaultRawCfg Nothing


validateCfg :: RawCfg -> ExceptT Error Aff Cfg
validateCfg (RawCfg rawCfg) = do
  case rawCfg.db of
    Just db -> do
      dbOptions <-
        mapExceptT liftEffect
          $ withExceptT (ValidateError <<< show)
          $ Db.validateDbOptions db
      pure $ Cfg { antiDdos: rawCfg.antiDdos
                 , webPort: rawCfg.webPort
                 , db: dbOptions }
    Nothing -> do
     -- XXX If no DB options in `RawCfg` then assume SQLite
     -- XXX and try to find its file:
      sqliteFilePath <-
        mapExceptT liftEffect
          $ withExceptT ValidateError
          $ Common.recognizePath Const.sqliteFilename Nothing
      let sqliteHowTo = Db.mkHowToConnectSQLite sqliteFilePath Nothing
      pure $ Cfg { antiDdos: rawCfg.antiDdos
                 , webPort: rawCfg.webPort
                 , db: Db.SQLiteBackend sqliteHowTo }


readCfg :: Common.AppResourcePath -> ExceptT Error Aff Cfg
readCfg = readCfg' >=> validateCfg

readCfg' :: Common.AppResourcePath -> ExceptT Error Aff RawCfg
readCfg' cfgFilePath = do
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


class MonadWriteCfg c where
  writeCfg :: c -> Common.AppResourcePath -> ExceptT Error Aff Unit

instance JSON.WriteForeign a => MonadWriteCfg a where
  writeCfg a cfgFilePath = do
    writeResult <-
      lift
      -- `try` turns exceptions into `Either <SomeException> a`,
      -- I analyze this Either in `case ...` converting the
      -- exception into string with `message`:
      $ try
      $ FSAff.writeTextFile UTF8
          (Common.showPath cfgFilePath)
          (JSON.writeJSON a)

    case writeResult of
      Left err -> throwError $ WriteError $ message err
      Right _ -> pure unit


-- TODO better to write RawCfg ?
-- |Writes the default config file but if such file already exists,
-- |raises `WriteError`
writeDefaultCfg
  :: Common.AppResourcePath
  -> Maybe AbsDir
  -> ExceptT Error Aff Unit
writeDefaultCfg cfgFilePath mbDir = do
  let sCfgFilePath = Common.showPath cfgFilePath
  cfgExists <- liftEffect $ FSSync.exists sCfgFilePath
  when cfgExists $
    throwError $ WriteError $
      "Configuration file "
        <> sCfgFilePath
        <> " already exists in this directory"
  writeCfg (defaultRawCfg mbDir) cfgFilePath
