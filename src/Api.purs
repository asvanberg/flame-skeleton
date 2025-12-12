module Api (User, listUsers) where

import Effect.Aff (Aff)
import Ajax (get) as Ajax

type User =
  { id :: String
  , first_name :: String
  , last_name :: String
  , email_address :: String
  }

listUsers :: Aff (Array User)
listUsers = Ajax.get "http://localhost:3001/users"
