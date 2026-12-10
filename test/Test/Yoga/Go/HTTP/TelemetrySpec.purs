module Test.Yoga.Go.HTTP.TelemetrySpec where

import Prelude

import Data.Array as Array
import Data.Either (either)
import Data.Maybe (Maybe(..))
import Data.Newtype (un)
import Effect.Aff (Aff, bracket)
import Effect.Class (liftEffect)
import Effect.Exception (error, throw)
import Effect.Unsafe (unsafePerformEffect)
import Go.IO (IO, throwIO, toAff)
import Go.IO.Context (background)
import Go.IO.Internal (IO(..))
import Go.Net.HTTP (HeaderName(..), HeaderValue(..), Method(..), Status(..), URL(..))
import Go.Net.HTTP as HTTP
import Go.OTel (class ToAttributeValue, Sampler(..), setup, synced)
import Go.OTel.Exporter.Memory (FinishedSpan, MemoryMetrics, MemorySpans)
import Go.OTel.Exporter.Memory as Memory
import Go.OTel.Propagation (injectHeadersIn)
import Go.OTel.Trace (SpanName(..), withSpan, withSpanIn)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Yoga.Go.HTTP.Om.API (registerAPI)
import Yoga.Go.HTTP.Om.Middleware (useMiddleware)
import Yoga.Go.HTTP.Om.Route (GET, Handler, Route, handle, respond)
import Yoga.Go.HTTP.Om.Server (Host(..), Port(..), closeAff, createServer, defaultServerOptions, listenAff)
import Yoga.Go.HTTP.Om.Telemetry (tracing)
import Yoga.HTTP.API.Path (type (/), type (:))
import Yoga.Om (ask)

type GetUser = Route GET ("users" / "id" : Int) {} (ok :: { body :: { id :: Int } })

getUser :: Handler GetUser ()
getUser = handle do
  { path } <- ask
  withSpan "load user" { user: UserId path.id } (respond @"ok" { id: path.id })

-- | A user, as a span attribute.
newtype UserId = UserId Int

derive newtype instance ToAttributeValue UserId

installed :: { spans :: MemorySpans, metrics :: MemoryMetrics }
installed = unsafePerformEffect do
  spans <- un IO Memory.spans
  metrics <- un IO Memory.metrics
  un IO (setup { service: "yoga-go-http-om-specs", sampler: AlwaysOn, spans: [ synced (Memory.spanExporter spans) ], metrics: [ Memory.metricReader metrics ] } {})
    >>= either (throw <<< show) (const (pure { spans, metrics }))

found :: String -> Array FinishedSpan -> IO FinishedSpan
found name spans = case Array.find (\span -> Memory.name span == SpanName name) spans of
  Just span -> pure span
  Nothing -> throwIO (error ("no span " <> name))

spec :: Spec Unit
spec = describe "Yoga.Go.HTTP.Om.Telemetry" do
  it "traces a request from the caller's span through the route into the handler's spans" do
    withTracedServer \baseURL -> toAff do
      answer <- withSpanIn background "client" {} \context ->
        HTTP.send (injectHeadersIn context (HTTP.clientRequest (Method "GET") (URL (baseURL <> "/users/7"))))
          >>= either (throwIO <<< error <<< show) pure
      HTTP.status answer `shouldEqual` Status 200
      spans <- Memory.finished installed.spans
      client <- found "client" spans
      server <- found "GET /users/:id" spans
      loading <- found "load user" spans
      Memory.traceId server `shouldEqual` Memory.traceId client
      Memory.parentSpanId server `shouldEqual` Just (Memory.spanId client)
      Memory.parentSpanId loading `shouldEqual` Just (Memory.spanId server)
      Memory.attribute "http.route" server `shouldEqual` Just "/users/:id"
      Memory.attribute "http.response.status_code" server `shouldEqual` Just "200"
      Memory.attribute "user" loading `shouldEqual` Just "7"
      HTTP.responseHeader (HeaderName "X-Request-Id") answer `shouldEqual` Just (HeaderValue (Memory.traceId server))
      duration <- Memory.value "http.server.request.duration" installed.metrics >>= either (throwIO <<< error <<< show) pure
      duration `shouldEqual` Just 1.0

withTracedServer :: (String -> Aff Unit) -> Aff Unit
withTracedServer test = bracket acquire (closeAff <<< _.server) (test <<< _.baseURL)
  where
  acquire = do
    let _ = installed
    server <- createServer defaultServerOptions # liftEffect
    registerAPI @{ getUser :: GetUser } { getUser } server # liftEffect
    useMiddleware tracing server # liftEffect
    address <- listenAff { host: Host "127.0.0.1", port: Port 0 } server
    pure { server, baseURL: "http://127.0.0.1:" <> show (un Port address.port) }
