-- | Threads that belong to a scope and whose ends are told to their owner.
--
-- A thread forked in a scope cannot outlive it, and cannot exist without
-- the scope knowing of it. However the thread ends — its action
-- returning, an exception, a cancel — its owner's report is called once
-- with which it was, so a thread's death is a value its owner acts on,
-- never something that just stops happening.
module Hat.Scope
    ( Scope
    , withScope
    , Task
    , forkIn
    , stopTask
    , ThreadEnd (..)
    , ending
    ) where

import Control.Concurrent.Async (Async, asyncWithUnmask, cancel)
import Control.Concurrent.STM
import Control.Exception
    (SomeAsyncException, SomeException (..), bracket, displayException, fromException, mask_, try)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

-- | How a thread ended.
data ThreadEnd
    = Returned
    | Died Text  -- ^ of an exception; its words
    | Cancelled  -- ^ by an exception thrown at it from outside
    deriving (Eq, Show)

-- | Run an action to its end and say how it ended. Nothing is rethrown:
-- an exception thrown at the thread to stop it is 'Cancelled', and the
-- caller, having been told to stop, is to return.
ending :: IO () -> IO ThreadEnd
ending action = try action >>= \case
    Right () -> pure Returned
    Left (e :: SomeException) -> pure $ case fromException e of
        Just (_ :: SomeAsyncException) -> Cancelled
        Nothing -> Died (words' e)
  where
    -- The exception's own words, without where it was thrown from.
    words' (SomeException inner) = T.pack (displayException inner)

-- | The threads now running in a scope.
data Scope = Scope
    { running :: TVar (Map Int (Async ()))
    , forked :: TVar Int  -- ^ how many have been forked, for their keys
    }

-- | A thread forked in a scope.
newtype Task = Task (Async ())

-- | Run with a scope for threads. By the time this returns, every thread
-- forked in the scope has been cancelled and has ended.
withScope :: (Scope -> IO a) -> IO a
withScope = bracket (Scope <$> newTVarIO Map.empty <*> newTVarIO 0)
    (\scope -> readTVarIO scope.running >>= mapM_ cancel)

-- | Fork a thread in a scope. When it ends the report is called in the
-- thread itself, masked, with how; a report must not block for long,
-- since stopping the thread waits for it.
forkIn :: Scope -> (ThreadEnd -> IO ()) -> IO () -> IO Task
forkIn scope report action = mask_ $ do
    key <- atomically (stateTVar scope.forked (\n -> (n, n + 1)))
    thread <- asyncWithUnmask $ \unmask -> do
        end <- ending (unmask action)
        -- The scope lists the thread by now, or will before it looks
        -- again: the fork and the listing are under one mask.
        atomically $ do
            listed <- Map.member key <$> readTVar scope.running
            check listed
            modifyTVar' scope.running (Map.delete key)
        report end
    Task thread <$ atomically (modifyTVar' scope.running (Map.insert key thread))

-- | Cancel a task and wait until it has ended and its end is reported.
stopTask :: Task -> IO ()
stopTask (Task thread) = cancel thread
