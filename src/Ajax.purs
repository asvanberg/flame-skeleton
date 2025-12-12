module Ajax (URL, get) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, printJsonDecodeError)
import Data.Either (Either(..))
import Effect.Aff (Aff)
import Effect.Exception (error)
import Foreign (unsafeFromForeign)
import Milkis as M
import Milkis.Impl.Window (windowFetch)

type URL = String

get :: forall a. (DecodeJson a) => URL -> Aff a
get url = do
  response <- fetch (M.URL url) M.defaultFetchOptions
  body <- M.json response
  case decodeJson (unsafeFromForeign body) of
    Left e -> throwError $ error $ printJsonDecodeError e
    Right a -> pure a

fetch :: M.Fetch
fetch = M.fetch windowFetch
