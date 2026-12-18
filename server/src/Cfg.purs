module Cfg
  ( Cfg(..)
  , readCfg
  , Error(..)
  ) where

import Prelude

import Control.Monad.Except (ExceptT, throwError, lift, runExceptT)
import Data.Either (Either(..))
import Simple.JSON as JSON
import AntiDdos as AntiDdos
import Pathy (Path(..))
import Data.Either (Either(..))
import Pathy (AbsFile)
import Pathy as Pathy
import Effect.Aff (Aff, try)
import Effect.Exception (message)
import Node.Encoding (Encoding(..))
import Node.FS.Aff as FS


data Error
  = ReadError String
  | DecodeError String


newtype Cfg = Cfg
  {
    antiDdos :: AntiDdos.Options
  }

derive newtype instance JSON.ReadForeign Cfg
derive newtype instance JSON.WriteForeign Cfg

readCfg :: AbsFile -> ExceptT Error Aff Cfg
readCfg cfgFilePath = do
  readResult <- lift $ try $ FS.readTextFile UTF8 (Pathy.debugPrintPath Pathy.posixPrinter cfgFilePath)
  buf <- case readResult of
    Left err -> throwError $ ReadError $ message err
    Right buf' -> pure buf'
  case JSON.readJSON buf of
    Left err -> throwError $ DecodeError $ show err
    Right cfg ->
      pure cfg
