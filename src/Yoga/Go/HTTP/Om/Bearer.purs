-- | Bearer tokens: routes that need a valid JWT, and roles in it.
-- |
-- | `authenticated` verifies the `Authorization: Bearer …` token of every request to the routes it
-- | wraps and hands the handler its claims as `auth`, which it reads with `ask`. A missing or
-- | invalid token is answered with 401 and `WWW-Authenticate: Bearer`, as RFC 6750 says, before the
-- | route runs.
-- |
-- | ```purescript
-- | getProfile :: Handler GetProfile (auth :: Verified Claims)
-- | getProfile = handle do
-- |   { auth } <- ask
-- |   respond @"ok" { user: (verifiedClaims auth).sub }
-- |
-- | registerAPIWith @API {} { getProfile: authenticated @Claims verifier { audience: "api" } getProfile } server
-- | ```
-- |
-- | DRAFT API: the names and types here are still being designed.
module Yoga.Go.HTTP.Om.Bearer
  ( authenticated
  , requireRole
  , bearerToken
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (toLower, trim)
import Data.String.CodeUnits as CodeUnits
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Go.IO (IO)
import Go.JWT (JWTError(..), Keys, Token(..), Verified, VerifyOptions, verifiedClaims, verifyJWT)
import Prim.Row (class Lacks, class Nub, class Union)
import Record as Record
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)
import Yoga.Go.HTTP.Om.Route.Handler (Handler(..))
import Yoga.Go.HTTP.Om.Server (ReplyBody(..), RequestHandle, requestHeader, sendingIO)
import Yoga.JSON (class ReadForeign, writeJSON)

-- | The token of an `Authorization: Bearer …` header.
bearerToken :: RequestHandle -> Maybe Token
bearerToken request = do
  header <- requestHeader "Authorization" request
  let text = trim header
  if toLower (CodeUnits.take 7 text) == "bearer " then Just (Token (trim (CodeUnits.drop 7 text))) else Nothing

-- | The handler, for requests with a token the keys verify; 401 for the others.
authenticated
  :: forall @claims route deps options rest merged
   . ReadForeign claims
  => Lacks "auth" deps
  => Union options rest VerifyOptions
  => Union options VerifyOptions merged
  => Nub merged VerifyOptions
  => Keys
  -> { | options }
  -> Handler route (auth :: Verified claims | deps)
  -> Handler route deps
authenticated keys options (Handler inner) = Handler \deps -> do
  let shape = inner (Record.insert (Proxy :: Proxy "auth") placeholder deps)
  shape
    { serving = \request finished -> case bearerToken request of
        Nothing -> unauthorized request "invalid_request" "a bearer token is required" *> liftEffect finished
        Just token -> do
          result <- verifyJWT @claims keys options token
          case result of
            Left problem -> unauthorized request "invalid_token" (describe problem) *> liftEffect finished
            Right auth -> (inner (Record.insert (Proxy :: Proxy "auth") auth deps)).serving request finished
    }
  where
  -- The route's method, pattern and body kind come from its type, not from `auth`; the runner
  -- that answers requests is built with each request's own claims.
  placeholder :: Verified claims
  placeholder = unsafeCoerce unit

-- | The handler, for requests whose verified claims have the role; 403 for the others.
requireRole
  :: forall claims route ctx
   . (claims -> Array String)
  -> String
  -> Handler route (auth :: Verified claims | ctx)
  -> Handler route (auth :: Verified claims | ctx)
requireRole rolesOf role (Handler inner) = Handler \context -> do
  let shape = inner context
  shape
    { serving = \request finished ->
        if Array.elem role (rolesOf (verifiedClaims context.auth)) then shape.serving request finished
        else forbidden request *> liftEffect finished
    }

unauthorized :: RequestHandle -> String -> String -> IO Unit
unauthorized request code description = sendingIO.reply
  { status: 401
  , headers: Object.singleton "WWW-Authenticate" ("Bearer error=\"" <> code <> "\", error_description=\"" <> description <> "\"")
  , body: JSONBody (writeJSON { error: code, error_description: description })
  }
  request

forbidden :: RequestHandle -> IO Unit
forbidden request = sendingIO.reply
  { status: 403
  , headers: Object.singleton "WWW-Authenticate" "Bearer error=\"insufficient_scope\""
  , body: JSONBody (writeJSON { error: "insufficient_scope" })
  }
  request

-- | What the client is told, without details an attacker could use.
describe :: JWTError -> String
describe = case _ of
  Expired _ -> "the token has expired"
  NotYetValid _ -> "the token is not valid yet"
  _ -> "the token is not valid"
