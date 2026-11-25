-- | Feeding a consumer that pulls its input, from a thread that may be
-- stopped while it fetches it.
module Hat.Supply
    ( supplied
    ) where

import Control.Concurrent.Async (asyncWithUnmask, wait, waitSTM)
import Control.Concurrent.STM
import Control.Exception (mask, onException, uninterruptibleMask_)

-- | Run a consumer in a thread of its own, with an action that gives it
-- its next chunk: each chunk is fetched by the calling thread, with the
-- first action, when the consumer asks. What the consumer made and the
-- chunks it was supplied, in order, go to the last action, which runs
-- masked: what was made is its to keep or dispose of.
--
-- The consumer's action waits only in STM, so it can be called from
-- inside a foreign call, while the calling thread stays stoppable in the
-- fetch. Once the calling thread is stopped the consumer's action gives
-- 'Nothing', at once and however often it is called; the consumer is to
-- end then, and what it made is handed to the third action to dispose of.
supplied
    :: IO chunk -> (IO (Maybe chunk) -> IO a) -> (a -> IO ()) -> (a -> [chunk] -> IO b) -> IO b
supplied fetch consume dispose use = do
    wanted <- newEmptyTMVarIO    -- the consumer is out of chunks
    ready <- newEmptyTMVarIO     -- its next one
    abandoned <- newTVarIO False
    let given = Nothing <$ (readTVar abandoned >>= check)
        pull = do
            asked <- atomically ((False <$ given) `orElse` (True <$ putTMVar wanted ()))
            if asked then atomically ((Just <$> takeTMVar ready) `orElse` given) else pure Nothing
        serve worker chunks = do
            next <- atomically $
                (Left <$> waitSTM worker) `orElse` (Right <$> takeTMVar wanted)
            case next of
                Left made -> pure (made, reverse chunks)
                Right () -> do
                    c <- fetch
                    atomically (putTMVar ready c)
                    serve worker (c : chunks)
        -- Not to be interrupted: the consumer, told to give up, ends at
        -- its next pull, and what it made by then has no other owner.
        giveUp worker = uninterruptibleMask_ $ do
            atomically (writeTVar abandoned True)
            wait worker >>= dispose
    -- Masked from the consumer's start but for the serving: however this
    -- thread is stopped, the consumer is told to give up and what it made
    -- is disposed of.
    mask $ \restore -> do
        worker <- asyncWithUnmask (\unmask -> unmask (consume pull))
        (made, chunks) <- restore (serve worker []) `onException` giveUp worker
        use made chunks
