-- | A stand-in for a Rex server that replays a scenario as recorded. It knows
-- no method and keeps no state beyond its place in the recording:
--
-- * On the control connection it walks the transcript. A line the server
--   sent is sent; at a line the client sent it waits for the client's next
--   message, whatever that is, and notes it when it is not the recorded
--   one.
-- * A recorded ticket is redacted, so each @data.connect@ response gets a
--   ticket made of the response's own id, and a data connection opening
--   with that ticket is sent the WELCOME and the messages of the stream
--   recorded under that number.
module Hat.Rex.ReplayServer
    ( withReplayServer
    ) where

import Control.Concurrent.Async (async, cancel, withAsync)
import Control.Exception (SomeException, bracket, finally, handle)
import Control.Monad (forever, void, when)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as BL
import Data.IORef
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.Socket qualified as N
import Network.WebSockets qualified as WS
import System.Directory (removeDirectoryRecursive)
import System.FilePath ((</>))
import System.Posix.Temp (mkdtemp)

import Hat.Base64 (base64Encode)
import Hat.Rex.Corpus
import Hat.Rex.Data (Nonce (..))

-- | Run with a scenario's control transcript and data connections served
-- on a Unix socket in a private directory, given the socket's path, that
-- directory, and an action listing how the client's messages differed
-- from the recorded ones.
withReplayServer
    :: [(Direction, Value)] -> [RecordedStream]
    -> (FilePath -> FilePath -> IO [String] -> IO a) -> IO a
withReplayServer recorded streams body = do
    strayed <- newIORef []
    handlers <- newIORef []
    bracket (mkdtemp "/tmp/hat-rex-replay-") removeDirectoryRecursive $ \dir ->
        bracket (N.socket N.AF_UNIX N.Stream N.defaultProtocol) N.close $ \listener -> do
            let path = dir </> "server.sock"
                serve conn = do
                    pending <- WS.makePendingConnection conn WS.defaultConnectionOptions
                    let accept proto = WS.acceptRequestWith pending
                            (WS.AcceptRequest (Just proto) [])
                    case WS.requestPath (WS.pendingRequest pending) of
                        "/api/control" -> accept "rex.control.v1" >>= \c -> control strayed c recorded
                        "/api/data" -> accept "rex.data.terminal.v1" >>= stream streams
                        _ -> pure ()
                accepting = forever $ do
                    (conn, _) <- N.accept listener
                    -- A client that hangs up ends its handler; nothing more.
                    h <- async (handle (\(_ :: SomeException) -> pure ()) (serve conn) `finally` N.close conn)
                    modifyIORef' handlers (h :)
            N.bind listener (N.SockAddrUnix path)
            N.listen listener 16
            withAsync accepting (\_ -> body path dir (reverse <$> readIORef strayed))
                `finally` (readIORef handlers >>= mapM_ cancel)

control :: IORef [String] -> WS.Connection -> [(Direction, Value)] -> IO ()
control strayed = go
  where
    go conn = \case
        [] -> forever (void (WS.receiveDataMessage conn))
        (ServerToClient, msg) : rest -> do
            WS.sendTextData conn (Aeson.encode (ticketed msg))
            go conn rest
        (ClientToServer, msg) : rest -> do
            got <- WS.receiveData conn
            when (Aeson.decode got /= Just msg) $ modifyIORef' strayed
                (("sent " <> B8.unpack (BL.toStrict got) <> " where the recorded client sent "
                    <> B8.unpack (BL.toStrict (Aeson.encode msg))) :)
            go conn rest

-- | A response carrying a ticket, with the ticket for its own id.
ticketed :: Value -> Value
ticketed = \case
    Object o
        | Just (String rid) <- KeyMap.lookup "id" o
        , Just (Object payload) <- KeyMap.lookup "payload" o
        , KeyMap.member "ticket" payload ->
            Object (KeyMap.insert "payload"
                (Object (KeyMap.insert "ticket" (String (ticketFor rid)) payload)) o)
    v -> v

-- | Sixteen bytes holding a request id, in unpadded base64url.
ticketFor :: Text -> Text
ticketFor rid = T.map url . T.dropWhileEnd (== '=') . TE.decodeUtf8 . base64Encode $
    TE.encodeUtf8 (T.justifyRight 16 '0' rid)
  where
    url = \case
        '+' -> '-'
        '/' -> '_'
        c -> c

stream :: [RecordedStream] -> WS.Connection -> IO ()
stream streams conn = do
    hello <- WS.receiveData conn
    let wanted = fst <$> B8.readInt (B.drop 1 hello)
    case find (\s -> Just s.number == wanted) streams of
        Nothing -> WS.sendBinaryData conn (B.pack [0x82, 0x01])
        Just s -> do
            WS.sendBinaryData conn (welcome s.nonce)
            steps s.steps
  where
    hangOn = forever (void (WS.receiveDataMessage conn))
    steps = \case
        Sent bytes : rest -> WS.sendBinaryData conn bytes >> steps rest
        Closed code reason : _ -> WS.sendCloseCode conn code reason >> hangOn
        Dropped : _ -> pure ()
        -- The recorded client ended a stream the server did not close by
        -- closing it itself.
        [] -> hangOn

-- | A WELCOME with a channel nonce, an empty reconnect token and the
-- retention Rex gives.
welcome :: Nonce -> ByteString
welcome (Nonce nonce) = BL.toStrict . BB.toLazyByteString $
    BB.word8 0x81 <> BB.byteString (B.replicate 19 0) <> BB.word32LE 60000 <> BB.word64LE nonce
