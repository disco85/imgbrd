module Main where

import Prelude hiding ((/))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import HTTPurple
import Effect.Class (liftEffect)
import Effect.Console (logShow)
import LinkPreview as LinkPreview
import Ip as Ip


data Route = Hello String
derive instance Generic Route _

route :: RouteDuplex' Route
route = mkRoute
  { "Hello": "hello" / segment
  }
  
main :: ServerM
main =
  serve { port: 8080 } { route, router }
  where
  router { route: Hello name } = do
    let ip = Ip.parse "192.168.1.2"
    liftEffect $ logShow ip
    result <- LinkPreview.preview "https://reddit.com" Nothing
    case result of
      Left e -> ok $ "Decoding error: " <> show e
      Right lp -> ok $ "Title: " <> show lp.title
