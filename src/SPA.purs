module SPA where

import Prelude

import Control.Alternative (guard)
import Data.Foldable (fold, or)
import Data.Traversable (sequence)

import Effect (Effect)
import Foreign (unsafeToForeign)

import Routing.PushState (makeInterface) as Routing

import Web.Event.EventTarget (addEventListener, eventListener)
import Web.HTML.Window (location, toEventTarget) as DOM
import Web.Event.Event as Event
import Web.HTML (window) as DOM
import Web.UIEvent.MouseEvent (altKey, button, ctrlKey, fromEvent, metaKey, shiftKey)
import Web.DOM.Element as Element
import Web.UIEvent.MouseEvent.EventTypes as ET
import Control.Monad.Maybe.Trans (MaybeT(MaybeT), runMaybeT)
import Web.DOM.ParentNode (QuerySelector(QuerySelector))
import Control.Monad.Trans.Class (lift)
import Web.HTML.Location (hash, pathname, search) as DOM

-- | Initialize Single-Page-Application routing by capturing all clicks on <a>
-- | tags and running the provided effect with the href.
-- |
-- | Returns the initial URL.
-- |
-- | Usage:
-- | ```purescript
-- | data Message = UrlChanged String
-- |
-- | main :: Effect Unit
-- | main = do
-- |   let appId = AppId "myApp"
-- |   initialUrl <- SPA.init (send appId <<< UrlChanged)
-- |   F.mount (QuerySelector "body") appId
-- |     { model: init initialUrl
-- |     , update
-- |     , view
-- |     , subscribe: []
-- |     }
-- | ```
init :: (String -> Effect Unit) -> Effect String
init handleUrl = do
  psi <- Routing.makeInterface
  void $ psi.listen $ handleUrl <<< _.path

  onClick <- eventListener $ \event -> runMaybeT $ do
    clickedElement <- MaybeT $ pure do
      let modifierButton = or <$> sequence [ altKey, ctrlKey, shiftKey, metaKey ]
      mouseEvent <- fromEvent event
      guard (not (modifierButton mouseEvent))
      guard (button mouseEvent == 0) -- main button
      Event.target event >>= Element.fromEventTarget

    anchor <- MaybeT $ Element.closest (QuerySelector "a") clickedElement
    href <- MaybeT $ Element.getAttribute "href" anchor
    lift $ Event.preventDefault event
    lift $ psi.pushState (unsafeToForeign unit) href -- this triggers psi.listen
  window <- DOM.window
  addEventListener ET.click onClick false (DOM.toEventTarget window)

  DOM.location window >>=
    fold <$> sequence [ DOM.pathname, DOM.hash, DOM.search ]
