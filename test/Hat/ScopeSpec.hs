module Hat.ScopeSpec (spec) where

import Control.Concurrent.MVar
import Control.Exception (ErrorCall (..), throwIO)
import Control.Concurrent.Async (AsyncCancelled (..))
import Control.Monad (replicateM_, void)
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

    it "tells it a stopped thread was cancelled, once the stop returns" $ do
        ended <- newEmptyMVar
        never <- newEmptyMVar
        withScope $ \scope -> do
            task <- forkIn scope (putMVar ended) (takeMVar never)
            stopTask task
            tryTakeMVar ended `shouldReturn` Just Cancelled

    it "leaves no thread running past the scope's end" $ do
        ends <- newMVar []
        never <- newEmptyMVar :: IO (MVar ())
        started <- newEmptyMVar
        withScope $ \scope -> do
            replicateM_ 5 $ forkIn scope (\end -> modifyMVar_ ends (pure . (end :)))
                (putMVar started () >> takeMVar never)
            replicateM_ 5 (takeMVar started)
        -- Every end was reported before the scope returned.
        readMVar ends `shouldReturn` replicate 5 Cancelled

    it "never takes an exception thrown at a thread to stop it for the thread's own" $ do
        ending (throwIO AsyncCancelled) `shouldReturn` Cancelled
        ending (throwIO (userError "x")) `shouldReturn` Died "user error (x)"
