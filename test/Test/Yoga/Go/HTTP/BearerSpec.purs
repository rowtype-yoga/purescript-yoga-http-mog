module Test.Yoga.Go.HTTP.BearerSpec (spec) where

import Prelude

import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..))
import Data.Newtype (un)
import Data.Time.Duration (Minutes(..))
import Data.Variant (Variant, case_, on)
import Type.Proxy (Proxy(..))
import Effect.Exception (Error)
import Effect.Aff (bracket)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Go.Bytes as Bytes
import Go.Crypto.HMAC (hmacKey)
import Go.Crypto.Password (Password(..), hashPassword)
import Go.IO (toAff)
import Go.JWT (Token(..), VerificationKey(..), Verified, hs256, keys, signJWT, verifiedClaims)
import Go.Net.HTTP (HeaderName(..), HeaderValue(..), Method(..), URL(..))
import Go.Net.HTTP as HTTP
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Yoga.Go.HTTP.Om.API (registerAPI)
import Yoga.Go.HTTP.Om.Bearer (authenticated, requireRole)
import Yoga.Go.HTTP.Om.Route (GET, Handler, Route, handle, respond)
import Yoga.Go.HTTP.Om.Security as Security
import Yoga.Go.HTTP.Om.Server (Host(..), Port(..), closeAff, createServer, defaultServerOptions, listenAff)
import Yoga.Go.HTTP.OmIO (runOmIO)
import Yoga.Om (ask)

type Claims = { sub :: String, roles :: Array String }

type MeRoute = Route GET "me" {} (ok :: { body :: { user :: String } })

type AdminRoute = Route GET "admin" {} (ok :: { body :: String })

type API = { me :: MeRoute, admin :: AdminRoute }

me :: Handler MeRoute (auth :: Verified Claims)
me = handle do
  { auth } <- ask
  respond @"ok" { user: (verifiedClaims auth).sub }

admin :: Handler AdminRoute (auth :: Verified Claims)
admin = handle (respond @"ok" "welcome")

spec :: Spec Unit
spec = describe "Yoga.Go.HTTP.Om.Bearer" do
  let secret = hmacKey (Bytes.fromString "a secret of at least thirty-two bytes!")
  let verifier = keys [ HS256Key Nothing secret ]
  let serve test = bracket start (closeAff <<< _.server) test
        where
        start = do
          server <- liftEffect (createServer defaultServerOptions)
          liftEffect $ registerAPI @API
            { me: authenticated @Claims verifier { audience: "api" } me
            , admin: authenticated @Claims verifier { audience: "api" } (requireRole _.roles "admin" admin)
            }
            server
          address <- listenAff { host: Host "127.0.0.1", port: Port 0 } server
          pure { server, base: "http://127.0.0.1:" <> show (un Port address.port) }
  let get base path token = toAff (HTTP.send ((HTTP.clientRequest (Method "GET") (URL (base <> path))) { headers = map (\(Token text) -> { name: HeaderName "Authorization", value: HeaderValue ("Bearer " <> text) }) token })) >>= either (liftEffect <<< throw <<< show) pure

  it "gives the handler the verified claims" do
    serve \{ base } -> do
      token <- liftEffect (signJWT (hs256 secret) { expiresIn: Minutes 5.0, audience: "api" } { sub: "u1", roles: [ "admin" ] })
      response <- get base "/me" [ token ]
      HTTP.status response `shouldEqual` HTTP.Status 200
      HTTP.responseBody response `shouldEqual` """{"user":"u1"}"""

  it "answers 401 with WWW-Authenticate without a token or with a bad one" do
    serve \{ base } -> do
      missing <- get base "/me" []
      HTTP.status missing `shouldEqual` HTTP.Status 401
      (un HeaderValue <$> HTTP.responseHeader (HeaderName "WWW-Authenticate") missing) `shouldEqual` Just "Bearer error=\"invalid_request\", error_description=\"a bearer token is required\""
      otherAudience <- liftEffect (signJWT (hs256 secret) { audience: "billing" } { sub: "u1", roles: [] :: Array String })
      wrong <- get base "/me" [ otherAudience ]
      HTTP.status wrong `shouldEqual` HTTP.Status 401

  it "answers 403 when the claims lack the role" do
    serve \{ base } -> do
      token <- liftEffect (signJWT (hs256 secret) { audience: "api" } { sub: "u1", roles: [ "reader" ] })
      response <- get base "/admin" [ token ]
      HTTP.status response `shouldEqual` HTTP.Status 403
      allowed <- liftEffect (signJWT (hs256 secret) { audience: "api" } { sub: "u2", roles: [ "admin" ] }) >>= \t -> get base "/admin" [ t ]
      HTTP.status allowed `shouldEqual` HTTP.Status 200

  it "throws wrongPassword in OmIO" do
    hash <- liftEffect (hashPassword (Password "right"))
    outcome <- toAff (runOmIO {} (Security.verifyPassword hash (Password "wrong")))
    describeOutcome outcome `shouldEqual` "wrongPassword"
  where
  describeOutcome :: forall a. Either (Variant (exception :: Error, wrongPassword :: Unit)) a -> String
  describeOutcome = case _ of
    Left variant -> onLabel variant
    Right _ -> "ok"
  onLabel = case_
    # on (Proxy :: _ "wrongPassword") (const "wrongPassword")
    # on (Proxy :: _ "exception") (const "exception")
