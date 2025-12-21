module Main (main) where

import Prelude

import Api as Api
import Data.Maybe (Maybe(Just))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Flame as F
import Web.DOM.ParentNode (QuerySelector(QuerySelector))
import Flame.Application (Update)
import Flame.Html.Attribute as HA
import Flame.Html.Element as HE
import Flame.Types (AppId(AppId), Html)
import Flame.Subscription (send)
import SPA as SPA

type Model =
  { n :: Int
  , users :: Array Api.User
  , url :: String
  }

data Message = Initialize | Increment | Decrement | UsersLoaded (Array Api.User) | UrlChanged String

init :: String -> Model
init initialUrl = { n: 0, users: [], url: initialUrl }

update :: Update Model Message
update model message = case message of
  Initialize -> model /\ [ Just <<< UsersLoaded <$> Api.listUsers ]
  UsersLoaded users -> F.noMessages $ model { users = users }
  Increment -> F.noMessages $ model { n = model.n + 1 }
  Decrement -> F.noMessages $ model { n = model.n - 1 }
  UrlChanged url -> F.noMessages $ model { url = url }

view :: Model -> Html Message
view model = HE.main []
  [ HE.button [ HA.onClick Decrement ] [ HE.text "-" ]
  , HE.text $ show model.n
  , HE.button [ HA.onClick Increment ] [ HE.text "+" ]
  , HE.menu_
      [ HE.li_ [ HE.a [ HA.href "/foo" ] [ HE.text "/foo" ] ]
      , HE.li_ [ HE.a [ HA.href "/bar#baz" ] [ HE.text "/bar#baz" ] ]
      , HE.li_ [ HE.a [ HA.href "/bar#foo" ] [ HE.text "/bar#foo" ] ]
      , HE.li_ [ HE.a [ HA.href "/foo?q=1" ] [ HE.text "/foo?q=1" ] ]
      , HE.li_ [ HE.a [ HA.href "/user/1" ] [ HE.text "/user/1" ] ]
      ]
  , HE.p_ [ HE.text "Current url: ", HE.text model.url ]
  , HE.table []
      [ HE.thead []
          [ HE.tr []
              [ HE.th [] [ HE.text "First name" ]
              , HE.th [] [ HE.text "Last name " ]
              , HE.th [] [ HE.text "E-mail address" ]
              ]
          ]
      , HE.tbody [] (map userRow model.users)
      ]
  ]

userRow :: Api.User -> Html Message
userRow user =
  HE.tr []
    [ HE.td [] [ HE.text user.first_name ]
    , HE.td [] [ HE.text user.last_name ]
    , HE.td [] [ HE.text user.email_address ]
    ]

main :: Effect Unit
main = do
  let appId = AppId "myApp"

  initialUrl <- SPA.init (send appId <<< UrlChanged)

  F.mount (QuerySelector "body") appId
    { model: init initialUrl
    , update
    , view
    , subscribe: []
    }
  send appId Initialize
