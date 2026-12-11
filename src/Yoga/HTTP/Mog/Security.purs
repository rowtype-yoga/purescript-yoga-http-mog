-- | purescript-go's security packages in `Mog`, the Om of yoga-http-mog's handlers. Failures a
-- | caller may want to handle are labels in the error row, which `handleErrors` takes apart or which
-- | propagate to the route, where a bearer route answers them with 401:
-- |
-- | - `wrongPassword`
-- | - `invalidToken`, `tokenExpired`, `tokenNotYetValid`, `wrongAudience`, `wrongIssuer`
-- | - `oauthError`, `invalidIDToken`
-- |
-- | Failures that are bugs or outages, such as an unreadable stored hash or an identity provider that
-- | can't be reached, are exceptions. Calls that go over the network take their Go context from
-- | `goContext` in the reader context, so that they stop when the request does.
-- |
-- | DRAFT API: the names and types here are still being designed.
module Yoga.HTTP.Mog.Security
  ( verifyPassword
  , hashPassword
  , signJWT
  , verifyJWT
  , exchange
  , refresh
  , discover
  , verifyIDToken
  , TokenErrors
  , TOKEN_ERRORS
  , WRONG_PASSWORD
  , INVALID_TOKEN
  , TOKEN_EXPIRED
  , TOKEN_NOT_YET_VALID
  , WRONG_AUDIENCE
  , WRONG_ISSUER
  , OAUTH_ERROR
  , INVALID_ID_TOKEN
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe)
import Effect.Class (liftEffect)
import Effect.Exception as Exception
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Go.Crypto.Password (Password, PasswordHash)
import Go.Crypto.Password as Password
import Go.IO.Context (Context)
import Go.JWT (JWTError(..), Keys, SignOptions, SigningKey, Token, Verified, VerifyOptions)
import Go.JWT as JWT
import Go.OAuth2 (AuthorizationCode, Client, ClientId, OAuthError, PKCEVerifier, RefreshToken, Tokens, IDToken)
import Go.OAuth2 as OAuth2
import Go.OIDC (Issuer, Nonce, OIDCError(..), Provider, VerifiedIDToken)
import Go.OIDC as OIDC
import Control.Monad.Reader (asks)
import Prim.Row (class Nub, class Union)
import Mog (GO_CONTEXT, Mog, liftIO, throw)
import Yoga.JSON (class ReadForeign, class WriteForeign)
import Type.Row (type (+))

type WRONG_PASSWORD r = (wrongPassword :: Unit | r)
type INVALID_TOKEN r = (invalidToken :: String | r)
type TOKEN_EXPIRED r = (tokenExpired :: String | r)
type TOKEN_NOT_YET_VALID r = (tokenNotYetValid :: String | r)
type WRONG_AUDIENCE r = (wrongAudience :: String | r)
type WRONG_ISSUER r = (wrongIssuer :: String | r)
type OAUTH_ERROR r = (oauthError :: OAuthError | r)
type INVALID_ID_TOKEN r = (invalidIDToken :: String | r)

-- | Every way a token can fail verification.
type TOKEN_ERRORS r = INVALID_TOKEN + TOKEN_EXPIRED + TOKEN_NOT_YET_VALID + WRONG_AUDIENCE + WRONG_ISSUER + r

type TokenErrors r = TOKEN_ERRORS r

verifyPassword :: forall ctx err. PasswordHash -> Password -> Mog ctx (WRONG_PASSWORD + err) Unit
verifyPassword hash password = liftEffect (Password.verifyPassword hash password) >>= case _ of
  Right _ -> pure unit
  Left _ -> throw { wrongPassword: unit }

hashPassword :: forall ctx err. Password -> Mog ctx err PasswordHash
hashPassword password = liftEffect (Password.hashPassword password)

signJWT
  :: forall ctx err options rest merged claims
   . Union options rest SignOptions
  => Union options SignOptions merged
  => Nub merged SignOptions
  => WriteForeign { | claims }
  => SigningKey
  -> { | options }
  -> { | claims }
  -> Mog ctx err Token
signJWT key options claims = liftEffect (JWT.signJWT key options claims)

-- | Verifies the token. A JWK Set that can't be fetched is an outage, so it throws.
verifyJWT
  :: forall @claims ctx err options rest merged
   . ReadForeign claims
  => Union options rest VerifyOptions
  => Union options VerifyOptions merged
  => Nub merged VerifyOptions
  => Keys
  -> { | options }
  -> Token
  -> Mog ctx (TOKEN_ERRORS + err) (Verified claims)
verifyJWT keys options token = liftIO (JWT.verifyJWT @claims keys options token) >>= case _ of
  Right verified -> pure verified
  Left problem -> case problem of
    Expired at -> throw { tokenExpired: at }
    NotYetValid from -> throw { tokenNotYetValid: from }
    WrongAudience audience -> throw { wrongAudience: audience }
    WrongIssuer issuer -> throw { wrongIssuer: issuer }
    KeysUnavailable why -> liftEffect (Exception.throw ("verifyJWT: the keys are unavailable: " <> why))
    other -> throw { invalidToken: show other }

goContext :: forall r err. Mog { | GO_CONTEXT + r } err Context
goContext = asks _.goContext >>= (liftEffect <<< Ref.read)

exchange
  :: forall r err
   . Client
  -> AuthorizationCode
  -> PKCEVerifier
  -> Mog { | GO_CONTEXT + r } (OAUTH_ERROR + err) Tokens
exchange client code verifier = do
  context <- goContext
  liftIO (OAuth2.exchange context client code verifier) >>= case _ of
    Right tokens -> pure tokens
    Left problem -> throw { oauthError: problem }

refresh
  :: forall r err
   . Client
  -> RefreshToken
  -> Mog { | GO_CONTEXT + r } (OAUTH_ERROR + err) Tokens
refresh client token = do
  context <- goContext
  liftIO (OAuth2.refresh context client token) >>= case _ of
    Right tokens -> pure tokens
    Left problem -> throw { oauthError: problem }

-- | Discovers the provider. One that can't be reached is an outage, so it throws.
discover :: forall r err. Issuer -> Mog { | GO_CONTEXT + r } err Provider
discover issuer = do
  context <- goContext
  liftIO (OIDC.discover context issuer) >>= case _ of
    Right provider -> pure provider
    Left problem -> liftEffect (Exception.throw (show problem))

verifyIDToken
  :: forall @claims r err
   . ReadForeign claims
  => Provider
  -> ClientId
  -> Maybe Nonce
  -> IDToken
  -> Mog { | GO_CONTEXT + r } (INVALID_ID_TOKEN + err) (VerifiedIDToken claims)
verifyIDToken provider clientId nonce token = do
  context <- goContext
  liftIO (OIDC.verifyIDToken @claims context provider clientId nonce token) >>= case _ of
    Right verified -> pure verified
    Left (InvalidIDToken why) -> throw { invalidIDToken: why }
    Left problem -> throw { invalidIDToken: show problem }
