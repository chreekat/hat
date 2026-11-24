-- | The hat binary driven as a black box inside a test-owned pty.
module Hat.PtyDriver
    ( Driver (..)
    , Client (..)
    , PtyFeed (..)
    , spawnDriver
    , closeDriver
    , testPath
    , devHatBinary
    , writePty
    , waitExit
    , screenText
    , awaitWith
    , awaitScreen
    , awaitExit
    , typeInto
    ) where

import Control.Concurrent.Async (Async, async, cancel, link)
import Control.Concurrent.STM
    (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, retry, writeTVar)
import Control.Exception (IOException, SomeException, catch, finally, try)
import Control.Monad (unless, when)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import Data.IORef
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import System.Directory (doesFileExist)
import System.Environment (getExecutablePath, lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (..), Handle, hClose, hSetBuffering)
import System.Posix.IO (fdToHandle)
import System.Posix.IO qualified as PIO
import System.Posix.Process (ProcessStatus (..))
import System.Posix.Terminal
    (TerminalState (Immediately), getTerminalAttributes, openPseudoTerminal, setTerminalAttributes)
import System.Process qualified as P
import System.Timeout (timeout)
import Test.Hspec

import Hat.Geometry
import Hat.Term.Emulator qualified as Emu
import Hat.Term.Pty (setWinsize)

-- PATH for spawned shells and the hat binary. Prepends the flake's
-- test-only tools (vim, htop via @HAT_TEST_TOOLS@) so the suite spawns
-- pinned binaries even though they are kept off the interactive PATH
-- (bug d9); falls back to the ambient PATH for everything else.
testPath :: IO String
testPath = do
    ambient <- fromMaybe "" <$> lookupEnv "PATH"
    tools <- lookupEnv "HAT_TEST_TOOLS"
    pure $ maybe ambient (<> (':' : ambient)) tools

-- | The hat executable of this build tree, beside the suite's own binary
-- (@<pkg>/t/hat-test/build/hat-test/hat-test@ and @<pkg>/x/hat/build/hat/hat@);
-- the suite's @build-tool-depends@ has cabal build it fresh first.
devHatBinary :: IO FilePath
devHatBinary = do
    self <- getExecutablePath
    let pkg = iterate takeDirectory self !! 5
        bin = pkg </> "x" </> "hat" </> "build" </> "hat" </> "hat"
    present <- doesFileExist bin
    unless present $ fail ("no hat executable at " <> bin <> "; run the suite through cabal test")
    pure bin

-- A hat client running inside a test-owned pty. The raw transcript
-- catches out-of-band messages ("[detached]"); the emulator models
-- what a human would see on the screen.
data Driver = Driver
    { pty :: Client
    , transcript :: IORef B8.ByteString
    , screen :: Emu.Emulator
    , fed :: TVar PtyFeed
    , pump :: Async ()  -- ^ see 'pumpPty'
    }

-- | How far a driver's pump has read its pty.
data PtyFeed
    = Feeding Int  -- ^ chunks ingested so far
    | PtyClosed    -- ^ the client side hung up; nothing more will come
    deriving Eq

-- The hat binary driven as a black box: a plain child process wired to a
-- test-owned pty. No controlling-terminal setup or in-process fork — just
-- 'createProcess' onto the pty slave, so the test binary is never forked.
data Client = Client
    { master :: Handle           -- our end of the pty
    , proch  :: P.ProcessHandle   -- the hat client process
    }

-- | Run a hat with the given arguments and environment on a fresh 80x24
-- pty. The caller closes the driver ('closeDriver').
spawnDriver :: FilePath -> [String] -> [(String, String)] -> IO Driver
spawnDriver bin args env = do
    let size = Size { rows = 24, cols = 80 }
    (masterFd, slaveFd) <- openPseudoTerminal
    setWinsize slaveFd size
    masterH <- fdToHandle masterFd
    -- hSetBuffering NoBuffering on the master does a hidden tcsetattr
    -- (GHC's setRaw clears ICANON) on the pty's one shared termios — the
    -- very state the hat client is about to inherit as its "original".
    -- Take that side effect before the client spawns and undo it, so the
    -- client sees (and must hand back) a cooked terminal.
    cooked <- getTerminalAttributes slaveFd
    hSetBuffering masterH NoBuffering
    setTerminalAttributes slaveFd cooked Immediately
    slaveH <- fdToHandle slaveFd
    -- A Handle of its own, so the pump's blocked read never holds the lock
    -- 'typeInto' writes through.
    readH <- fdToHandle =<< PIO.dup masterFd
    (_, _, _, ph) <-
        P.createProcess (P.proc bin args)
            { P.std_in  = P.UseHandle slaveH
            , P.std_out = P.UseHandle slaveH
            , P.std_err = P.UseHandle slaveH
            , P.close_fds = True
            , P.new_session = True
            , P.cwd = Just "/tmp"
            , P.env = Just env
            }
    t <- newIORef ""
    emu <- Emu.newEmulator size 1000
    fedV <- newTVarIO (Feeding 0)
    pumpA <- async (pumpPty readH t emu fedV)
    link pumpA
    let d = Driver
            { pty = Client { master = masterH, proch = ph }
            , transcript = t
            , screen = emu
            , fed = fedV
            , pump = pumpA
            }
    pure d

-- | Stop reading a driver's pty and hang it up. The master stays open
-- until here -- never closed by the collector mid-test, which would hang
-- up a client still attached.
closeDriver :: Driver -> IO ()
closeDriver d = (cancel d.pump >> hClose d.pty.master)
    `catch` \(_ :: SomeException) -> pure ()

-- | Drain the client's pty for as long as it is open, as a real terminal
-- does, into the transcript and the screen model.
pumpPty :: Handle -> IORef B8.ByteString -> Emu.Emulator -> TVar PtyFeed -> IO ()
pumpPty readH t emu fedV = loop `finally` hClose readH
  where
    loop = do
        -- Linux reports EIO at pty EOF, once the client and its slave are gone.
        r <- try (B.hGetSome readH 65536)
        case r of
            Right chunk | not (B8.null chunk) -> do
                modifyIORef' t (<> chunk)
                _ <- Emu.feed emu chunk
                atomically $ modifyTVar' fedV $ \case
                    Feeding n -> Feeding (n + 1)
                    PtyClosed -> PtyClosed
                loop
            Right _ -> closed
            Left (_ :: IOException) -> closed
    closed = atomically (writeTVar fedV PtyClosed)

writePty :: Client -> B8.ByteString -> IO ()
writePty c bs = B.hPut c.master bs `catch` \(_ :: IOException) -> pure ()

-- Block on the real child exit — no polling, no clock.
waitExit :: Client -> IO ProcessStatus
waitExit c = Exited <$> P.waitForProcess c.proch

screenText :: Driver -> IO T.Text
screenText d = do
    scr <- Emu.snapshot d.screen
    pure $ T.unlines [Emu.screenRowText scr r | r <- [0 .. 23]]

-- Recheck as the pty delivers until the given check passes; fail after 10s.
awaitWith :: String -> (Driver -> IO Bool) -> Driver -> IO ()
awaitWith what check d = do
    r <- timeout 10_000_000 go
    case r of
        Just () -> pure ()
        Nothing -> do
            scr <- screenText d
            expectationFailure $
                "timed out waiting for " <> what
                <> "\nscreen:\n" <> T.unpack scr
  where
    go = do
        seen <- readTVarIO d.fed
        ok <- check d
        unless ok $ case seen of
            PtyClosed -> do
                t <- readIORef d.transcript
                expectationFailure $ "pty closed while waiting for " <> what
                    <> "\ntranscript: " <> show t
            Feeding _ -> do
                atomically $ readTVar d.fed >>= \now -> when (now == seen) retry
                go

-- What a user would see on screen.
awaitScreen :: Driver -> T.Text -> IO ()
awaitScreen d needle = awaitWith (show needle) check d
  where
    check drv = T.isInfixOf needle <$> screenText drv

awaitExit :: Driver -> IO ProcessStatus
awaitExit d = do
    r <- timeout 10_000_000 $ do
        atomically $ readTVar d.fed >>= \f -> unless (f == PtyClosed) retry
        waitExit d.pty
    maybe (expectationFailure "timed out waiting for exit"
            >> waitExit d.pty) pure r

typeInto :: Driver -> B8.ByteString -> IO ()
typeInto d = writePty d.pty

