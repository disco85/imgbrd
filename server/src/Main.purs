module Main where

import Prelude hiding ((/))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.Functor (void)
import Data.Tuple (Tuple(..))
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
  | AppEnvError String

instance Show Error where
  show (CfgPathError s) = "CfgPathError: " <> s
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
    Cli.Init args -> logShow $ cliOptions.command -- TODO
    Cli.Run args -> launchAff_ $ doRunCommand args

--TODO rename cfgFilePath to cfgPath everywhere

-- ranWithCfgFile :: Maybe AnyFile -> Effect Cfg.CfgPath
-- ranWithCfgFile mbCfgPath = do
--   cwd <- Common.getCwd
--   pure case mbCfgPath of
--     Just (Left f) -> sandbox rootDir f
--     Just (Right f) -> sandbox cwd f
--     Nothing -> sandbox cwd $ Const.cfgFileName

-- |Tries to return the `Cfg.CfgPath` (path to config file) from `AnyFile` if
-- |it is known. If it is not, the default config file name is used in the CWD
ranWithCfgFile :: Maybe AnyFile -> ExceptT String Effect Cfg.CfgPath
ranWithCfgFile mbAnyCfgPath = do
  cwd <- liftEffect $ Common.getCwd
  let
    Tuple (sandboxDir :: AbsDir) (plainCfgPath :: AbsFile) =
      case mbAnyCfgPath of
        Just (Left f) -> Tuple rootDir f
        Just (Right f) -> Tuple cwd (cwd </> f)
        Nothing -> Tuple cwd (cwd </> Const.cfgFileName)
    (resCfgPath :: Maybe Cfg.CfgPath) = sandbox sandboxDir plainCfgPath
  case resCfgPath of
    Nothing -> throwError
               $ "Cannot sandbox config path "
              <> Common.showPath plainCfgPath
              <> " in sandbox dir "
              <> Common.showPath sandboxDir
    Just r -> pure r


handleErrors :: forall a m. MonadEffect m => m (Either Error a) -> m Unit
handleErrors mresult = do
  result <- mresult
  case result of
    Left err -> liftEffect $ logShow err
    Right _ -> pure unit


doRunCommand :: Cli.RunOptions -> Aff Unit
doRunCommand runOptions = do
  handleErrors $ runExceptT do
    cfgPath <-
      mapExceptT liftEffect
        $ withExceptT CfgPathError
        $ ranWithCfgFile runOptions.cfgFilePath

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
