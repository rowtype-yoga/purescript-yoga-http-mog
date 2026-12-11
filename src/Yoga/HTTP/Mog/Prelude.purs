-- | One import for a handler module: everything `Mog.Prelude` has, plus routes, handlers and their
-- | answers, and bearer-token authentication.
-- |
-- | ```purescript
-- | import Yoga.HTTP.Mog.Prelude
-- |
-- | type GetUser = Route GET ("users" / "id" : UserId) {} (ok :: { body :: User }, notFound :: { body :: { error :: String } })
-- |
-- | getUser :: Handler GetUser UsersContext
-- | getUser = handle do
-- |   { path } <- ask
-- |   Users.find path.id
-- |     # handleErrors { userNotFound: \_ -> reject @"notFound" { error: "no such user" } }
-- |     >>= respond @"ok"
-- | ```
module Yoga.HTTP.Mog.Prelude
  ( module Mog.Prelude
  , module Exports
  ) where

import Mog.Prelude

import Yoga.HTTP.API.Path (type (/), type (:), type (:?)) as Exports
import Yoga.HTTP.API.Route.Encoding (JSON, PlainText) as Exports
import Yoga.HTTP.API.Route.Method (DELETE, GET, PATCH, POST, PUT) as Exports
import Yoga.HTTP.API.Route.Route (Route) as Exports
import Yoga.HTTP.Mog.Bearer (authenticated) as Exports
import Yoga.HTTP.Mog.Server (takeOver) as Exports
import Yoga.HTTP.Mog.Route.Handler (Handler, handle, reject, respond, respondNoContent) as Exports
