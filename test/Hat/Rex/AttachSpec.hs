-- | @hat attach --rex@ end to end: the real binary on a pty, against a
-- stand-in server on a Unix socket.
module Hat.Rex.AttachSpec (spec) where

import Control.Exception (bracket)
import Data.ByteString qualified as B
import Data.IORef (readIORef)
import Data.Text qualified as T
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.Posix.Process (ProcessStatus (..))
import Test.Hspec

import Hat.PtyDriver
import Hat.Rex.ReplayServer
import Hat.Term.Emulator qualified as Emu

spec :: Spec
spec = do
    hat <- runIO devHatBinary
    it "draws a recorded session's window as the recording leaves it, then detaches" $
        withReplayServer "r19-window" $ \socket home strayed -> do
            path <- testPath
            terminfo <- lookupEnv "TERMINFO_DIRS"
            let env = [("PATH", path), ("TERM", "xterm-256color"), ("HOME", home)]
                    <> maybe [] (\v -> [("TERMINFO_DIRS", v)]) terminfo
            bracket (spawnDriver hat ["attach", "--rex", socket] env) closeDriver $ \d -> do
                -- The tiled pane, the floating pane in its border over it,
                -- and the status line with the second window and the title.
                awaitWith "the window as the recording leaves it" (\drv -> do
                    scr <- Emu.snapshot drv.screen
                    let rows = [ Emu.screenRowText scr r | r <- [0 .. 23] ]
                    pure $ any ("wrapped" `T.isPrefixOf`) rows
                        && any (T.isInfixOf "\x2502right-4") rows
                        && any (T.isInfixOf "\x250c\x2500") rows
                        && "[main] 1:one* 2:two" `T.isPrefixOf` last rows
                        && "\"my-title\" [read-only]" `T.isInfixOf` last rows) d
                typeInto d "\x02\&d"
                awaitExit d `shouldReturn` Exited ExitSuccess
                (B.isInfixOf "[detached]" <$> readIORef d.transcript) `shouldReturn` True
            strayed `shouldReturn` []
