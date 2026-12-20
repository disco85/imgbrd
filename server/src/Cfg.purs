module Cfg
  ( Cfg(..)
  , readCfg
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
import Net as Net


data Error
  = ReadError String
  | DecodeError String

instance Show Error where
  show (ReadError s) = "ReadError: " <> s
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
