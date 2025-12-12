module Main (main) where

import Prelude

import Effect (Effect)
import Flame as F
import Web.DOM.ParentNode (QuerySelector(QuerySelector))
import Flame.Application (Update)
import Flame.Html.Attribute as HA
import Flame.Html.Element as HE
import Flame.Types (AppId(AppId), Html)
import Flame.Subscription (send)

type Model = Int

data Message = Initialize | Increment | Decrement

init :: Model
init = 0

update :: Update Model Message
update model message = F.noMessages $ case message of
  Initialize -> 10
  Increment -> model + 1
  Decrement -> model - 1

view :: Model -> Html Message
view model = HE.main []
  [ HE.button [ HA.onClick Decrement ] [ HE.text "-" ]
  , HE.text $ show model
  , HE.button [ HA.onClick Increment ] [ HE.text "+" ]
  ]

main :: Effect Unit
main = do
  let appId = AppId "myApp"
  F.mount (QuerySelector "body") appId
    { model: init
    , update
    , view
    , subscribe: []
    }
  send appId Initialize
