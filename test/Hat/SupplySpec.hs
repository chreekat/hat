module Hat.SupplySpec (spec) where

import Control.Concurrent.Async (async, cancel)
import Control.Concurrent.MVar
import Data.IORef
import System.Timeout (timeout)
import Test.Hspec

import Hat.Supply

spec :: Spec
spec = describe "a supplied consumer" $ do
    it "is given each chunk it asks for, and makes of them what it will" $ do
        left <- newIORef "abc"
        let fetch = atomicModifyIORef' left (\cs -> (drop 1 cs, take 1 cs))
            consume pull = pull >>= \case
                Just c@(_ : _) -> (c <>) <$> consume pull
                _ -> pure ""
        supplied fetch consume (\_ -> pure ()) (\made chunks -> pure (made, chunks))
            `shouldReturn` ("abc", ["a", "b", "c", ""])

    it "is told to give up however often it asks, once its supplier is stopped" $ do
        fetching <- newEmptyMVar
        never <- newEmptyMVar :: IO (MVar String)
        disposed <- newEmptyMVar
        let consume pull = pull >>= \case
                Just _ -> consume pull
                -- Asks on, past being told.
                Nothing -> length . filter (== Nothing) <$> sequence (replicate 3 pull)
        supplying <- async $
            supplied (putMVar fetching () >> takeMVar never) consume (putMVar disposed) (\_ _ -> pure ())
        takeMVar fetching
        timeout 5_000_000 (cancel supplying) `shouldReturn` Just ()
        tryTakeMVar disposed `shouldReturn` Just 3
