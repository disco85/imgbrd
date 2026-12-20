module Main where

import Prelude hiding ((/))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Functor (void)
import HTTPurple
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Console (logShow)
import LinkPreview as LinkPreview
import Conv as Conv
import Net as Net
import Ip as Ip
import Cli as Cli
import Cfg as Cfg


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
    Cli.Run args -> startNormalRun args.port


startNormalRun :: Net.Port -> Effect Unit -- ServerM
startNormalRun port = do
  void $ serve { port: Conv.conv' @Int port } { route, router }
  where
  router { route: Hello name } = do
    let ip = Ip.parse "192.168.1.2"
    liftEffect $ logShow ip
    result <- LinkPreview.preview "https://reddit.com" Nothing
    case result of
      Left e -> ok $ "Decoding error: " <> show e
      Right lp -> ok $ "Title: " <> show lp.title
