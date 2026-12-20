module Main where

import Prelude hiding ((/))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.Functor (void)
import HTTPurple
import Control.Monad.Except.Trans (runExceptT, except, withExceptT)
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Class (liftEffect)
import Effect.Console (logShow, log)
import Effect.Exception (error)
import Pathy (AnyFile, sandbox, rootDir, (</>))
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


ranWithCfgFile :: Maybe AnyFile -> Effect (Maybe Cfg.CfgPath)
ranWithCfgFile mbCfgPath = do
  cwd <- Common.getCwd
  pure case mbCfgPath of
    Just (Left f) ->
      sandbox rootDir f
    Just (Right f) ->
      sandbox cwd (cwd </> f)
    Nothing ->
      sandbox cwd (cwd </> Const.cfgFileName)


doRunCommand :: Cli.RunOptions -> Aff Unit -- ServerM
doRunCommand runOptions = do
  result <- runExceptT do
    mbCfgPath <-
      liftEffect
      $ ranWithCfgFile runOptions.cfgFilePath
    cfgPath <-
      except
      $ maybe
          (Left
           $ CfgPathError
           $ "Cannot load "
          <> show runOptions.cfgFilePath
          )
          Right
          mbCfgPath
    appSt <-
      withExceptT
      (AppEnvError <<< show)
      $ AppState.newEnv cfgPath

    liftEffect $ serve
      { port: Conv.conv' @Int
              $ (unwrap (unwrap appSt).cfg).webPort
      }
      { route, router }

  case result of
    Left err -> liftEffect $ logShow err
    Right _ -> pure unit

  where
  router { route: Hello name } = do
    let ip = Ip.parse "192.168.1.2"
    liftEffect $ logShow ip
    result <- LinkPreview.preview "https://reddit.com" Nothing
    case result of
      Left e -> ok $ "Decoding error: " <> show e
      Right lp -> ok $ "Title: " <> show lp.title
