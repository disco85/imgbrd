module Main where

import Prelude

import Effect (Effect)
import Flame (Html, mount_, noMessages)
import Flame.Application (Application)
import Flame.Html.Element as HE
import Flame.Html.Attribute as HA
import Web.DOM.ParentNode (QuerySelector(..))

type Model = Int

data Message
  = Increment
  | Decrement

view :: Model -> Html Message
view model =
  HE.div_
    [ HE.h1_ [ HE.text "Hello, Flame!" ]
    , HE.button
        [ HA.onClick Decrement ]
        [ HE.text "-" ]
    , HE.span_
        [ HE.text (show model) ]
    , HE.button
        [ HA.onClick Increment ]
        [ HE.text "+" ]
    ]

update :: Model -> Message -> Model
update model message =
  case message of
    Increment -> model + 1
    Decrement -> model - 1

app :: Application Model Message
app =
  { model: 0
  , view
  , update: \model message -> noMessages (update model message)
  , subscribe: []
  }

main :: Effect Unit
main =
  mount_ (QuerySelector "body") app
