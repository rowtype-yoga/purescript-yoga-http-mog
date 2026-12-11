module Test.Yoga.HTTP.Mog.WebSocketSpec (spec) where

import Prelude

import Data.Either (Either(..), either)
import Data.Maybe (fromMaybe)
import Data.Newtype (un)
import Data.Tuple.Nested (type (/\), (/\))
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Foreign.Object as Object
import Go.IO (IO, forkIO, throwIO, toAff)
import Go.IO.MVar (newEmptyMVar, putMVar, takeMVar)
import Go.Net.HTTP (TakeOver, URL(..))
import Go.Net.WebSocket (CloseReason(..), Connection)
import Go.Net.WebSocket as WebSocket
import Test.Spec (Spec, describe, it)
import Yoga.HTTP.API.Path (type (/), type (:))
import Yoga.HTTP.API.Route.Method (GET)
import Test.Spec.Assertions (shouldEqual)
import Yoga.HTTP.Mog.Server (Host(..), Port(..), RequestData, Server, close, takeOver, createServer, defaultServerOptions, listen)

spec :: Spec Unit
spec = describe "addTakeOver" do
  it "upgrades a route to a WebSocket that knows the route's path parameters" do
    toAff do
      server /\ url <- started
      connection <- WebSocket.dial (url "/rooms/kitchen") >>= orThrow
      WebSocket.receive connection >>= shouldShow "(Right (Text \"welcome to kitchen\"))"
      _ <- WebSocket.sendText connection "moin"
      WebSocket.receive connection >>= shouldShow "(Right (Text \"moin\"))"
      _ <- WebSocket.close WebSocket.normalClosure (CloseReason "") connection
      close server

  it "closes taken-over connections with goingAway when the server closes" do
    toAff do
      server /\ url <- started
      connection <- WebSocket.dial (url "/rooms/hall") >>= orThrow
      _ <- WebSocket.receive connection
      ended <- newEmptyMVar
      _ <- forkIO (WebSocket.receive connection >>= putMVar ended)
      close server
      takeMVar ended >>= shouldShow "(Left (Closed 1001 \"server shutting down\"))"
  where
  shouldShow :: forall a. Show a => String -> a -> IO Unit
  shouldShow expected actual = show actual `shouldEqual` expected

started :: IO (Server /\ (String -> URL))
started = do
  server <- createServer defaultServerOptions # liftEffect
  takeOver @GET @("rooms" / "room" : String) room server # liftEffect
  bound <- listen { host: Host "127.0.0.1", port: Port 0 } server
  pure (server /\ \path -> URL ("ws://127.0.0.1:" <> show (un Port bound.port) <> path))

room :: RequestData -> TakeOver
room { pathParams } = WebSocket.upgrade WebSocket.defaultAcceptOptions \connection -> do
  _ <- WebSocket.sendText connection ("welcome to " <> fromMaybe "nowhere" (Object.lookup "room" pathParams))
  echo connection

echo :: Connection -> IO Unit
echo connection = WebSocket.receive connection >>= case _ of
  Right message -> WebSocket.send connection message *> echo connection
  Left _ -> pure unit

orThrow :: forall error a. Show error => Either error a -> IO a
orThrow = either (throwIO <<< error <<< show) pure
