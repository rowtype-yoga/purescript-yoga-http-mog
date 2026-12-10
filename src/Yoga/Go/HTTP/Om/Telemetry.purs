-- | OpenTelemetry for a yoga-go-http-om server: a span per request that continues the caller's
-- | trace, the request duration histogram, and a request id. DRAFT: the API is still being
-- | designed.
-- |
-- | ```purescript
-- | useMiddleware tracing server
-- | ```
-- |
-- | The span is named by the method and the route, `GET /users/:id`, and carries OpenTelemetry's
-- | HTTP attributes. Handlers run inside it: their `withSpan`s are its children, as the span is in
-- | their context's `goContext`. A 5xx marks it failed.
module Yoga.Go.HTTP.Om.Telemetry
  ( tracing
  , requestDuration
  ) where

import Prelude

import Data.DateTime.Instant (diff)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (un)
import Data.Time.Duration (Milliseconds(..))
import Effect.Class (liftEffect)
import Effect.Now (now)
import Foreign.Object as Object
import Go.Net.HTTP (Method(..), Path(..), Status(..))
import Go.OTel.Metric (Histogram, histogram, recordIn, withBuckets, withUnit)
import Go.OTel.Propagation (extract)
import Go.OTel.Trace (SpanName(..), SpanStatus(..), setAttributesOn, setNameOn, setStatusOn, spanOf, traceId, withSpanIn)
import Yoga.Go.HTTP.Om.Middleware (Middleware(..))
import Yoga.Go.HTTP.Om.Server (RequestHandle, RoutePattern(..), requestContext, requestHeader, requestHeaders, requestMethod, requestPath, requestRoute, responseStatus, setRequestContext, setResponseHeader)

-- | OpenTelemetry's `http.server.request.duration`, in seconds.
requestDuration :: Histogram ("http.request.method" :: Method, "http.route" :: Maybe RoutePattern, "http.response.status_code" :: Status)
requestDuration = histogram @"http.server.request.duration" "Duration of HTTP server requests"
  # withUnit "s"
  # withBuckets [ 0.005, 0.01, 0.025, 0.05, 0.075, 0.1, 0.25, 0.5, 0.75, 1.0, 2.5, 5.0, 7.5, 10.0 ]

-- | A span per request, the duration histogram and `X-Request-Id`: the caller's, or the trace id.
tracing :: Middleware
tracing = Middleware \request serve -> do
  incoming <- requestContext request # liftEffect
  let parent = extract incoming (Object.toArrayWithKey (\name value -> { name, value }) (requestHeaders request))
  routeBefore <- requestRoute request # liftEffect
  started <- now # liftEffect
  let method = Method (requestMethod request)
  withSpanIn parent (title method routeBefore) { "http.request.method": method, "url.path": Path (requestPath request) } \context -> do
    let span = spanOf context
    setRequestContext context request
    setResponseHeader "X-Request-Id" (requestId request (traceId span)) request
    serve
    status <- Status <$> responseStatus request
    route <- requestRoute request # liftEffect
    finished <- now # liftEffect
    let Milliseconds elapsed = diff finished started
    liftEffect do
      when (route /= routeBefore) (setNameOn span (SpanName (title method route)))
      setAttributesOn span { "http.response.status_code": status, "http.route": route }
      when (status >= Status 500) (setStatusOn span (Failed ("HTTP " <> show (un Status status))))
      recordIn context requestDuration (elapsed / 1000.0) { "http.request.method": method, "http.route": route, "http.response.status_code": status }
  where
  title (Method method) route = method <> maybe "" (\(RoutePattern pattern) -> " " <> pattern) route

requestId :: RequestHandle -> Maybe String -> String
requestId request traced = case requestHeader "X-Request-Id" request of
  Just given -> given
  Nothing -> fromMaybe "" traced
