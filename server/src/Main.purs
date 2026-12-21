module Main where

import Prelude hiding ((/))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.Functor (void)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import HTTPurple
import Control.Monad.Except.Trans
  (runExceptT, except, withExceptT, mapExceptT, ExceptT)
import Control.Monad.Error.Class (throwError)
import Control.Monad.Trans.Class (lift)
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Class (liftEffect, class MonadEffect)
import Effect.Console (logShow, log)
import Effect.Exception (error)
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


data Error
  = CfgPathError String
  | WriteCfgError String
  | AppEnvError String

instance Show Error where
  show (CfgPathError s) = "CfgPathError: " <> s
  show (WriteCfgError s) = "WriteCfgError: " <> s
  show (AppEnvError s) = "AppEnvError: " <> s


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
--TODO catch all exceptions and convert them to SystemError (add such)

-- |Common processing of application errors
handleErrors
  :: forall a m
   . MonadEffect m
  => m (Either Error a)
  -> m Unit
handleErrors mresult = do
  result <- mresult
  case result of
    Left err -> liftEffect $ logShow err
    Right _ -> pure unit


doRunCommand :: Cli.RunOptions -> Aff Unit
doRunCommand runOptions =
  handleErrors $ runExceptT do
    cfgPath <-
      mapExceptT liftEffect
      $ withExceptT CfgPathError
      $ Cli.getCfgPath runOptions.cfgFilePath

    appSt <-
      withExceptT
      (AppEnvError <<< show)
      $ AppState.newEnv cfgPath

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
  handleErrors $ runExceptT do
    (initDir :: AbsDir) <- liftEffect $ Cli.getInitDir $ initOptions.initDir
    cfgPath <-
      mapExceptT liftEffect
      $ withExceptT CfgPathError
      $ Cli.getCfgPath
      $ Just
      $ Left
      $ initDir </> Const.cfgFileName

    withExceptT
      (WriteCfgError <<< show)
      $ Cfg.writeDefaultCfg cfgPath
