-- | A typed `yoga-http-api` server adapter for Go programs compiled with Iris, on Go's `net/http`.
-- |
-- | Define one API type, register the handler record, then call `listen`.
module Yoga.HTTP.Mog
  ( module Yoga.HTTP.Mog.Server
  , module Yoga.HTTP.Mog.Server.Layer
  , module Yoga.HTTP.Mog.Route
  , module Yoga.HTTP.Mog.API
  , module Mog
  , module Yoga.HTTP.Mog.Middleware
  ) where

import Yoga.HTTP.Mog.API (registerAPI, registerAPILayer, registerAPIWith)
import Yoga.HTTP.Mog.Middleware (Middleware(..), answerJSON, aroundHandler, useMiddleware, withMiddleware)
import Yoga.HTTP.Mog.Route (Handler(..), handle, handleAff, mapReject, reject, rejectWith, respond, respondNoContent, respondNotModified, respondWith)
import Yoga.HTTP.Mog.Server (BodyKind(..), BodyLimit(..), BoundAddress, Host(..), ListenOptions, Port(..), RequestData, RequestHandle, Server, ServerOptions, addRoute, addRouteAff, addTakeOver, takeOver, close, closeAff, createServer, defaultServerOptions, listen, listenAff, requestData, requestHeader, requestMethod, requestPath, responseStatus, setResponseHeader, sendResponse, sendResponseAff, sendResponseWithoutBody, sendResponseWithoutBodyAff)
import Yoga.HTTP.Mog.Server.Layer (BoundAddressL, ServerL, listenLayer, serverLayer)
import Mog (Mog, liftIO, runMog)
