-- Threads with fresh (1k) stacks walk the same never-yet-used String
-- literals in step, one stack frame deeper per literal, so that somewhere
-- along the way a thread enters a literal with its stack chunk all but
-- full. A healthy runtime finishes every round at once; exit 3 means a
-- thread never came back from a literal.
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate)
import Control.Monad
import Data.Char (ord)
import GHC.Conc.Sync (threadStatus)
import System.Environment (getArgs)
import System.Exit
import System.IO
import System.Timeout (timeout)

import Batches (batches)

-- One frame per literal: the literal is entered under all the frames of
-- the literals before it.
walk :: [String] -> Int
walk [] = 0
walk (s : ss) = case s of
    [] -> walk ss
    (c : _) -> ord c + walk ss
{-# NOINLINE walk #-}

-- The walk as a thread's own computation: no two threads share its thunk.
walkOwn :: Int -> [String] -> Int
walkOwn i ss = i + walk ss
{-# NOINLINE walkOwn #-}

-- Run the continuation under n more frames, to vary where the walk's
-- frames fall in the stack chunk.
pad :: Int -> (() -> Int) -> Int
pad 0 k = k ()
pad n k = 1 + pad (n - 1) k
{-# NOINLINE pad #-}

main :: IO ()
main = do
    args <- getArgs
    -- "shared": the threads of a round evaluate one thunk between them.
    -- "own" (the default): each evaluates its own, sharing only the literals.
    let shared = args == ["shared"]
        threads = 6 :: Int
    forM_ (zip [0 :: Int ..] batches) $ \(r, batch) -> do
        go <- newEmptyMVar
        let together = walkOwn r batch
        started <- forM [1 .. threads] $ \i -> do
            done <- newEmptyMVar
            t <- forkIO $ do
                readMVar go
                n <- evaluate (pad (r `mod` 8) (\() -> if shared then together else walkOwn i batch))
                putMVar done n
            pure (t, done)
        putMVar go ()
        res <- timeout 5000000 (mapM (takeMVar . snd) started)
        case res of
            Just _ -> pure ()
            Nothing -> do
                -- The thread ids are held to here, so a stuck thread stays
                -- stuck for us to see instead of being told it loops.
                ss <- mapM (threadStatus . fst) started
                hPutStrLn stderr ("HANG in round " <> show r <> ": "
                    <> show (zip (map fst started) ss))
                exitWith (ExitFailure 3)
    putStrLn "ok"
