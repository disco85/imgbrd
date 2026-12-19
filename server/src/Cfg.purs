module Cfg
  ( Cfg(..)
  , readCfg
  , Error(..)
  ) where

import Prelude

import Control.Monad.Except (ExceptT, throwError, lift, runExceptT)
import Simple.JSON as JSON
import AntiDdos as AntiDdos
import Data.Maybe (Maybe(..))
import Data.Either (Either(..))
import Pathy.Printer as Printer
import Pathy.Phantom as PathyPhantom
import Pathy (Abs, File, SandboxedPath)
-- import Pathy as Pathy
import Effect.Aff (Aff, try)
-- import Effect.Class (liftEffect)
import Effect.Exception (message)
import Node.Encoding (Encoding(..))
import Node.FS.Aff as FS
import Node.Process as Process
import Node.Platform as Platform


data Error
  = ReadError String
  | DecodeError String


newtype Cfg = Cfg
  {
    antiDdos :: AntiDdos.Options
  }

derive newtype instance Show Cfg
derive newtype instance JSON.ReadForeign Cfg
derive newtype instance JSON.WriteForeign Cfg


pathPrinter :: Printer.Printer
pathPrinter = do
  case Process.platform of
    Just Platform.Win32 -> Printer.windowsPrinter
    _ -> Printer.posixPrinter

showPath
  :: forall a b
  .  PathyPhantom.IsRelOrAbs a
  => PathyPhantom.IsDirOrFile b
  => SandboxedPath a b
  -> String
showPath = Printer.printPath pathPrinter


readCfg :: SandboxedPath Abs File -> ExceptT Error Aff Cfg
readCfg cfgFilePath = do
  readResult <- lift
    $ try
    $ FS.readTextFile UTF8
    $ showPath cfgFilePath
  buf <- case readResult of
    Left err -> throwError $ ReadError $ message err
    Right buf' -> pure buf'
  case JSON.readJSON buf of
    Left err -> throwError $ DecodeError $ show err
    Right cfg ->
      pure cfg
