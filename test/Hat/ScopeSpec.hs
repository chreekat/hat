module Hat.ScopeSpec (spec) where

import Control.Concurrent (forkIO, killThread, myThreadId, throwTo)
import Control.Concurrent.Async (async, asyncThreadId, cancel, wait)
import Control.Concurrent.MVar
import Control.Exception
    (AsyncException (..), ErrorCall (..), SomeException, finally, throwIO, try)
import Control.Monad (replicateM_, void)
import System.Timeout (timeout)
import Test.Hspec

import Hat.Scope

spec :: Spec
spec = describe "thread scope" $ do
    it "tells a thread's owner that its action returned" $ do
        ended <- newEmptyMVar
        withScope $ \scope -> do
            void (forkIn scope (putMVar ended) (pure ()))
            takeMVar ended `shouldReturn` Returned

    it "tells it the words of the exception a thread died of" $ do
        ended <- newEmptyMVar
        withScope $ \scope -> do
            void (forkIn scope (putMVar ended) (throwIO (ErrorCall "boom")))
            takeMVar ended `shouldReturn` Died "boom"

    it "tells it a stopped thread was stopped, once the stop returns" $ do
        ended <- newEmptyMVar
        never <- newEmptyMVar
        withScope $ \scope -> do
            task <- forkIn scope (putMVar ended) (takeMVar never)
            stopTask task
            tryTakeMVar ended `shouldReturn` Just Stopped

    it "tells it a thread died that was thrown at by anyone but its owner" $ do
        ended <- newEmptyMVar
        never <- newEmptyMVar :: IO (MVar ())
        withScope $ \scope -> do
            self <- newEmptyMVar
            void (forkIn scope (putMVar ended) (myThreadId >>= putMVar self >> takeMVar never))
            thread <- takeMVar self
            killThread thread
            takeMVar ended `shouldReturn` Died "thread killed"
            void (forkIn scope (putMVar ended) (throwIO StackOverflow))
            takeMVar ended `shouldReturn` Died "stack overflow"

    it "leaves no thread running past the scope's end" $ do
        ends <- newMVar []
        never <- newEmptyMVar :: IO (MVar ())
        started <- newEmptyMVar
        withScope $ \scope -> do
            replicateM_ 5 $ forkIn scope (\end -> modifyMVar_ ends (pure . (end :)))
                (putMVar started () >> takeMVar never)
            replicateM_ 5 (takeMVar started)
        -- Every end was reported before the scope returned.
        readMVar ends `shouldReturn` replicate 5 Stopped

    it "forks nothing once it is ending" $ do
        never <- newEmptyMVar :: IO (MVar ())
        started <- newEmptyMVar
        refused <- newEmptyMVar
        ran <- newEmptyMVar
        withScope $ \scope -> do
            void . forkIn scope (\_ -> pure ()) $
                (putMVar started () >> takeMVar never) `finally`
                    (try (forkIn scope (\_ -> pure ()) (putMVar ran ())) >>= putMVar refused . void)
            takeMVar started
        r <- takeMVar refused
        either (\(e :: SomeException) -> show e) (const "forked") r
            `shouldBe` "the scope is ending"
        tryTakeMVar ran `shouldReturn` Nothing

    it "does not return while a thread of its own runs, whatever is thrown at its owner" $ do
        never <- newEmptyMVar :: IO (MVar ())
        started <- newEmptyMVar
        stopping <- newEmptyMVar
        gate <- newEmptyMVar
        returned <- newEmptyMVar
        owner <- async $
            withScope (\scope -> do
                void . forkIn scope (\_ -> pure ()) $
                    (putMVar started () >> takeMVar never) `finally` (putMVar stopping () >> takeMVar gate)
                takeMVar never)
                `finally` putMVar returned ()
        takeMVar started
        canceller <- async (cancel owner)
        takeMVar stopping
        void (forkIO (throwTo (asyncThreadId owner) (ErrorCall "again")))
        -- A deadline, not a wait: the scope cannot return before the gate opens.
        timeout 20_000 (takeMVar returned) `shouldReturn` Nothing
        putMVar gate ()
        takeMVar returned
        wait canceller

    it "tells a thread's end whole, though the thread is stopped as it tells it" $ do
        telling <- newEmptyMVar
        gate <- newEmptyMVar
        told <- newEmptyMVar
        withScope $ \scope -> do
            task <- forkIn scope (\end -> putMVar telling () >> takeMVar gate >> putMVar told end) (pure ())
            takeMVar telling
            stopper <- async (stopTask task)
            -- A deadline, not a wait: the stop cannot return before the end is told.
            timeout 20_000 (wait stopper) `shouldReturn` Nothing
            putMVar gate ()
            wait stopper
            tryTakeMVar told `shouldReturn` Just Returned
