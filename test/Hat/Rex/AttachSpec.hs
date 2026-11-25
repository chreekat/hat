-- | @hat attach --rex@ end to end: the real binary on a pty, against a
-- stand-in server on a Unix socket.
module Hat.Rex.AttachSpec (spec) where

import Control.Exception (bracket)
import Data.Aeson (Value, object, (.=))
import Data.Aeson.Types (Parser, parseMaybe, withObject, (.:))
import Data.ByteString qualified as B
import Data.IORef (readIORef)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.Posix.Process (ProcessStatus (..))
import Test.Hspec

import Hat.PtyDriver
import Hat.Client.Rex (platform)
import Hat.Rex.Control (RequestNo (..), dataConnect, hello, request)
import Hat.Rex.Corpus
import Hat.Rex.ReplayServer
import Hat.Term.Emulator qualified as Emu

-- | Attach the hat of this build to a server replaying a scenario, wait
-- for the screen's rows to satisfy something, detach, and expect the
-- client to have sent what the scenario's client did: every message of
-- it, in its place, and none besides. The scenario's client says hello
-- from this system, whichever it was recorded on.
attachTo
    :: FilePath -> [(Direction, Value)] -> [RecordedStream] -> String -> ([Text] -> Bool) -> IO ()
attachTo hat recorded streams what shown =
    withReplayServer (fromHere recorded) streams $ \socket home strayed -> do
        path <- testPath
        terminfo <- lookupEnv "TERMINFO_DIRS"
        let env = [("PATH", path), ("TERM", "xterm-256color"), ("HOME", home)]
                <> maybe [] (\v -> [("TERMINFO_DIRS", v)]) terminfo
        bracket (spawnDriver hat ["attach", "--rex", socket] env) closeDriver $ \d -> do
            awaitWith what (\drv -> do
                scr <- Emu.snapshot drv.screen
                pure (shown [ Emu.screenRowText scr r | r <- [0 .. 23] ])) d
            typeInto d "\x02\&d"
            awaitExit d `shouldReturn` Exited ExitSuccess
            (B.isInfixOf "[detached]" <$> readIORef d.transcript) `shouldReturn` True
        strayed `shouldReturn` []

-- | A transcript with its hello as this system's client sends it.
fromHere :: [(Direction, Value)] -> [(Direction, Value)]
fromHere = \case
    (ClientToServer, _) : rest -> (ClientToServer, hello platform) : rest
    other -> other

-- | The id of a message, when it is a response.
responseTo :: Value -> Maybe Text
responseTo = parseMaybe (withObject "message" $ \o -> do
    "response" <- o .: "type" :: Parser Text
    o .: "id")

spec :: Spec
spec = do
    hat <- runIO devHatBinary
    let name = "r19-window"

    it "draws a recorded session's window as the recording leaves it, then detaches" $ do
        recorded <- transcript name
        streams <- recordedStreams name
        -- The tiled pane, the floating pane in its border over it, and the
        -- status line with the second window and the title.
        attachTo hat recorded streams "the window as the recording leaves it" $ \rows ->
            any ("wrapped" `T.isPrefixOf`) rows
                && any (T.isInfixOf "\x2502right-4") rows
                && any (T.isInfixOf "\x250c\x2500") rows
                && "[main] 1:one* 2:two" `T.isPrefixOf` last rows
                && "\"my-title\" [read-only]" `T.isInfixOf` last rows

    it "opens a pane's stream again, with a new ticket, when its connection drops" $ do
        recorded <- transcript name
        streams <- recordedStreams name
        -- The recording as far as the attach and its two streams, the
        -- first of them cut off after its first message. What the client
        -- must then ask for, and the answer, are written out here: the
        -- recording holds no dropped connection.
        Just sid <- pure $ listToMaybe
            [ s | (ClientToServer, v) <- recorded
            , Just s <- [parseMaybe (withObject "attach" $ \o -> do
                "session.attach" <- o .: "method" :: Parser Text
                o .: "payload" >>= (.: "session_id")) v] ]
        first : second : _ <- pure streams
        let attach = takeThrough ((== Just "4") . responseTo . snd) recorded
            again = 5 :: Int
            asked = (ClientToServer, request (RequestNo again) (dataConnect sid first.block))
            answer = (ServerToClient, object
                [ "type" .= ("response" :: Text), "id" .= T.pack (show again), "seq" .= (1 :: Int)
                , "payload" .= object ["ticket" .= ("<redacted>" :: Text)] ])
            cut = first { steps = take 1 first.steps <> [Dropped] }
            whole = first { number = again }
        attachTo hat (attach <> [asked, answer]) [cut, second, whole]
            "the first pane's later output" $ \rows ->
                -- Only the stream opened again holds it.
                any ("wrapped" `T.isPrefixOf`) rows && any (T.isInfixOf "right-4") rows
  where
    takeThrough p xs = case break p xs of
        (kept, x : _) -> kept <> [x]
        (kept, []) -> kept
