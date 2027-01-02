module Main where

import Prelude hiding ((/))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.Functor (void)
import Data.Function (identity)
import Data.Bifunctor (lmap)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import HTTPurple
import Control.Monad.Except.Trans
  (runExceptT, except, withExceptT, mapExceptT, ExceptT(..))
import Control.Monad.Error.Class (throwError, try, liftEither)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Reader.Trans (ReaderT(..), ask, runReaderT)
import Effect (Effect)
import Effect.Aff (Aff, launchAff_, attempt)
import Effect.Class (liftEffect, class MonadEffect)
import Effect.Console (logShow, log)
import Effect.Exception as Exception
import Pathy (AnyFile, AbsFile, AbsDir, sandbox, rootDir, (</>))
import LinkPreview as LinkPreview
import AppState as AppState
import Common as Common
import Const as Const
import Conv as Conv
import Net as Net
import Ip as Ip
import Cli as Cli
import Cfg as Cfg
import Db as Db


data Error
  = CfgPathError String
  | DbPathError String
  | WriteCfgError String
  | CreateDbError String
  | AppEnvError String
  | ExceptionError String

instance Show Error where
  show (CfgPathError s) = "CfgPathError: " <> s
  show (DbPathError s) = "DbPathError: s" <> s
  show (WriteCfgError s) = "WriteCfgError: " <> s
  show (CreateDbError s) = "CreateDbError: " <> s
  show (AppEnvError s) = "AppEnvError: " <> s
  show (ExceptionError s) = "ExceptionError: " <> s


data Route = Hello String
derive instance Generic Route _

route :: RouteDuplex' Route
route = mkRoute
  { "Hello": "hello" / segment
  }
  
main :: Effect Unit -- ServerM
main = do
  dispatchCli

{-
main :: Effect Unit
main = do
  closingHandler <- serve 8080 { route, router }
  onSignal SIGINT closingHandler
  onSignal SIGTERM closingHandler
-}

dispatchCli :: Effect Unit
dispatchCli = do
  cliOptions <- Cli.runCli
  -- logShow $ cliOptions
  case cliOptions.command of
    Cli.Init args -> launchAff_ $ doInitCommand args
    Cli.Run args -> launchAff_ $ doRunCommand args

--TODO rename cfgFilePath to cfgPath everywhere

instance Common.ExhibitExceptions Aff Error where
  exhibitExceptions =
    -- the same as (having an arg `action`):
    -- do
    --   eitherResult <- attempt action
    --   pure $ lmap (ExceptionError <<< show) eitherResult
    map (lmap $ ExceptionError <<< show) <<< attempt

-- instance Common.ExhibitExceptions Effect Error where
--   exhibitExceptions = map (lmap $ ExceptionError <<< show) <<< Exception.try

-- |Common processing of application errors
handleErrors
  :: forall a
   . ExceptT Error Aff a
  -> Aff Unit
handleErrors action = do
  result <-
    Common.gatherErrors @Exception.Error
      (ExceptionError <<< show) identity action
  case result of
    -- TODO add normal logging
    Left err -> liftEffect $ logShow err
    Right _ -> pure unit



doRunCommand :: Cli.RunOptions -> Aff Unit
doRunCommand runOptions =
  handleErrors do -- $ runExceptT do
    -- Inside `Except Error Aff Unit` monad...
    -- but JS exceptions can be raisen - `handleErrors` catches them
    cfgPath <-
      mapExceptT liftEffect
        $ withExceptT CfgPathError
            (Common.recognizePath Const.cfgFileName runOptions.cfgFilePath)
    appSt <-
      withExceptT
        (AppEnvError <<< show)
        (AppState.newEnv cfgPath)
    liftEffect $ serve
      { port: Conv.conv' @Int
            $ (unwrap (unwrap appSt).cfg).webPort
      }
      { route, router }
  where
    router { route: Hello name } = do
      let ip = Ip.parse "192.168.1.2"
      liftEffect $ logShow ip
      result <- LinkPreview.preview "https://reddit.com" Nothing
      case result of
        Left e -> ok $ "Decoding error: " <> show e
        Right lp -> ok $ "Title: " <> show lp.title


doInitCommand :: Cli.InitOptions -> Aff Unit
doInitCommand initOptions =
  -- Errors are caught and processed by `handleErrors`:
  handleErrors do
    (initDir :: AbsDir) <-
      liftEffect $ Cli.getInitDir $ initOptions.initDir
    cfgPath <-
      mapExceptT liftEffect
        $ withExceptT CfgPathError
        $ Common.recognizePath
            Const.cfgFileName
            (Just $ Left $ initDir </> Const.cfgFileName)

    -- XXX Currently, by default, SQLite DB is deploied in
    -- XXX the `initDir`. In the future (to support other DBs)
    -- XXX some JSON file can be expected in this dir with
    -- XXX instructions what DB and how should be initialized
    dbPath <-
      mapExceptT liftEffect
        $ withExceptT DbPathError
        $ Common.recognizePath
            Const.sqliteFilename
            (Just $ Left $ initDir </> Const.sqliteFilename)

    withExceptT
      (WriteCfgError <<< show)
      (Cfg.writeDefaultCfg cfgPath $ Just initDir)

    withExceptT
      (CreateDbError <<< show @Db.Error) $ do -- in ExceptT
        let howTo = Db.mkHowToConnectSQLite dbPath Nothing
        dbRef <- liftEffect $ Db.newSQLiteDbM howTo
        ExceptT
          $ liftEffect              -- Effect Left/Right -> Aff Left/Right
          $ Db.runDbM dbRef         -- Effect Left/Right
          $ runExceptT              -- m (Either ..), m ~ SQLiteDbM/DbM
          $ Db.create @Db.Error @Db.SQLiteDbM  -- use instance for SQLiteDb!
