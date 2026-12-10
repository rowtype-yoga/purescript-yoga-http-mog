module Yoga.Go.HTTP.OmIO
  ( OmIO(..)
  , ParOmIO(..)
  , runOmIO
  , liftIO
  ) where

import Prelude

import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.Error.Class (class MonadError, class MonadThrow, throwError)
import Control.Monad.Reader (class MonadAsk, class MonadReader, ReaderT, ask, asks, runReaderT)
import Control.Monad.Rec.Class (class MonadRec)
import Control.Parallel (class Parallel, parallel, sequential)
import Control.Monad.Trans.Class (lift)
import Data.Either (Either(..), either)
import Data.Variant (Variant)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception (Error)
import Effect.Ref as Ref
import Go.IO (IO, throwIO, try)
import Go.IO.Internal (ParIO)
import Go.OTel.Trace (class HasGoContext, class MonadTrace, errorFailure, goContextRef, onFailure, variantFailure)

newtype OmIO ctx err a = OmIO (ReaderT ctx (ExceptT (Variant (exception :: Error | err)) IO) a)

derive newtype instance Functor (OmIO ctx err)
derive newtype instance Apply (OmIO ctx err)
derive newtype instance Applicative (OmIO ctx err)
derive newtype instance Bind (OmIO ctx err)
derive newtype instance Monad (OmIO ctx err)
derive newtype instance MonadRec (OmIO ctx err)
derive newtype instance MonadAsk ctx (OmIO ctx err)
derive newtype instance MonadReader ctx (OmIO ctx err)
derive newtype instance MonadThrow (Variant (exception :: Error | err)) (OmIO ctx err)
derive newtype instance MonadError (Variant (exception :: Error | err)) (OmIO ctx err)

instance MonadEffect (OmIO ctx err) where
  liftEffect effect = liftIO (liftEffect effect)

liftIO :: forall ctx err a. IO a -> OmIO ctx err a
liftIO action = OmIO (lift (lift action))

runOmIO :: forall ctx err a. ctx -> OmIO ctx err a -> IO (Either (Variant (exception :: Error | err)) a)
runOmIO context (OmIO om) = runExceptT (runReaderT om context)

-- | `OmIO` whose `<*>` runs both sides at the same time, each on a thread of its own, with the
-- | same context, as `ParIO` does for `IO`. When either side fails, the whole fails with the
-- | left one's failure; the other side still runs to its end.
newtype ParOmIO ctx err a = ParOmIO (ctx -> ParIO (Either (Variant (exception :: Error | err)) a))

instance Functor (ParOmIO ctx err) where
  map f (ParOmIO run) = ParOmIO \context -> map (map f) (run context)

instance Apply (ParOmIO ctx err) where
  apply (ParOmIO functions) (ParOmIO values) = ParOmIO \context ->
    apply <$> functions context <*> values context

instance Applicative (ParOmIO ctx err) where
  pure value = ParOmIO \_ -> pure (Right value)

instance Parallel (ParOmIO ctx err) (OmIO ctx err) where
  parallel action = ParOmIO \context -> parallel (runOmIO context action)
  sequential (ParOmIO run) = do
    context <- ask
    outcome <- liftIO (sequential (run context))
    either throwError pure outcome

-- | The span an `OmIO` runs in is the `Context` in its context's `goContext` field, which a
-- | handler gets from the request: `withSpan` and `@~` set it to the child span's context for
-- | their block and restore it afterwards. They record a failure in either channel, a variant of
-- | the error row or an exception the `IO` throws, and pass it on unchanged.
instance HasGoContext ctx => MonadTrace (OmIO ctx err) where
  traceContext = asks goContextRef >>= \reference -> Ref.read reference # liftEffect
  localTraceContext traced action = do
    reference <- asks goContextRef
    previous <- Ref.read reference # liftEffect
    Ref.write traced reference # liftEffect
    result <- onFailure action \_ -> Ref.write previous reference
    Ref.write previous reference # liftEffect
    pure result
  onFailure action handler = do
    context <- ask
    outcome <- liftIO (try (runOmIO context action))
    case outcome of
      Left thrown -> liftIO (liftEffect (handler (errorFailure thrown)) *> throwIO thrown)
      Right (Left failure) -> liftEffect (handler (variantFailure failure)) *> throwError failure
      Right (Right value) -> pure value
