-- | Threads that belong to a scope and whose ends are told to their owner.
--
-- A thread forked in a scope cannot outlive it, and cannot exist without
-- the scope knowing of it. However the thread ends — its action
-- returning, an exception, a stop — its owner's report is called once
-- with which it was, so a thread's death is a value its owner acts on,
-- never something that just stops happening.
module Hat.Scope
    ( Scope
    , withScope
    , ScopeEnding (..)
    , Task
    , forkIn
    , stopTask
    , ThreadEnd (..)
    ) where

import Control.Concurrent.Async (Async, asyncWithUnmask, cancel, uninterruptibleCancel)
import Control.Concurrent.STM
import Control.Exception
    ( Exception (..), SomeAsyncException, SomeException (..), bracket, fromException, mask_, onException, try
    , uninterruptibleMask_ )
import Control.Monad (unless, when)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

-- | How a thread ended.
data ThreadEnd
    = Returned
    | Died Text
        -- ^ of an exception, one thrown at it by other than its owner
        -- included; its words
    | Stopped  -- ^ by its owner: 'stopTask', or the end of its scope
    deriving (Eq, Show)

-- | The threads now running in a scope.
data Scope = Scope
    { running :: TVar (Map Int Task)
    , forked :: TVar Int   -- ^ how many have been forked, for their keys
    , forking :: TVar Int  -- ^ how many forks are under way, their threads not yet listed
    , ending :: TVar Bool  -- ^ whether the scope forks no more
    }

-- | A thread forked in a scope.
data Task = Task
    { thread :: Async ()
    , stopping :: TVar Bool  -- ^ whether its owner has stopped it
    }

-- | Thrown to one who forks in a scope that is ending.
data ScopeEnding = ScopeEnding

instance Show ScopeEnding where
    show ScopeEnding = "the scope is ending"

instance Exception ScopeEnding

-- | Run with a scope for threads. By the time this returns, every thread
-- forked in the scope has been stopped and has ended, its end reported;
-- nothing thrown at the caller meanwhile cuts that short, so a thread
-- that will not end when stopped holds the caller for as long.
withScope :: (Scope -> IO a) -> IO a
withScope = bracket
    (Scope <$> newTVarIO Map.empty <*> newTVarIO 0 <*> newTVarIO 0 <*> newTVarIO False)
    (\scope -> uninterruptibleMask_ $ do
        atomically (writeTVar scope.ending True)
        tasks <- atomically $ do
            readTVar scope.forking >>= check . (== 0)
            readTVar scope.running
        mapM_ (atomically . (`writeTVar` True) . (.stopping)) tasks
        mapM_ (uninterruptibleCancel . (.thread)) tasks)

-- | Fork a thread in a scope. When it ends the report is called in the
-- thread itself with how, and nothing thrown at the thread interrupts
-- it; a report must not block for long, since stopping the thread waits
-- for it. In a scope that is ending nothing is forked, and
-- 'ScopeEnding' is thrown.
forkIn :: Scope -> (ThreadEnd -> IO ()) -> IO () -> IO Task
forkIn scope report action = mask_ $ do
    key <- atomically $ do
        over <- readTVar scope.ending
        when over (throwSTM ScopeEnding)
        modifyTVar' scope.forking (+ 1)
        stateTVar scope.forked (\n -> (n, n + 1))
    stopping <- newTVarIO False
    ended <- newTVarIO False
    let run :: (forall b. IO b -> IO b) -> IO ()
        run unmask = do
            result <- try (unmask action)
            uninterruptibleMask_ $ do
                stopped <- atomically $ do
                    writeTVar ended True
                    modifyTVar' scope.running (Map.delete key)
                    readTVar stopping
                report $ case result of
                    Right () -> Returned
                    Left (e :: SomeException) -> case fromException e of
                        Just (_ :: SomeAsyncException) | stopped -> Stopped
                        _ -> Died (words' e)
    thread <- asyncWithUnmask run
        `onException` atomically (modifyTVar' scope.forking (subtract 1))
    let task = Task { thread, stopping }
    atomically $ do
        modifyTVar' scope.forking (subtract 1)
        gone <- readTVar ended
        unless gone (modifyTVar' scope.running (Map.insert key task))
    pure task
  where
    -- The exception's own words, without where it was thrown from.
    words' (SomeException inner) = T.pack (displayException inner)

-- | Stop a task and wait until it has ended and its end is reported.
stopTask :: Task -> IO ()
stopTask task = do
    atomically (writeTVar task.stopping True)
    cancel task.thread
