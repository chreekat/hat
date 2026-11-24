-- | @hat attach --rex@: this process as a client of a Rex server. It shows a
-- session's active window, read-only: every pane the window draws is
-- mirrored into a local emulator from its own data connection, and the
-- panes are drawn at their places with borders and a status line. No hat
-- server is involved, and nothing is kept between attaches: each pane
-- starts from the server's snapshot.
module Hat.Client.Rex
    ( runRexAttach
    , localTerm
    , platform
    , DetachKeys (..)
    , detachKeys
    , PaneShown (..)
    , Program (..)
    , paneContent
    ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel, race, withAsync)
import Control.Concurrent.STM
import Control.Exception (IOException, bracket, bracket_, displayException, finally, handle)
import Control.Monad (forM, forM_, join, when)
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import GHC.Foreign qualified as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import Network.Socket (close)
import System.Environment (lookupEnv)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (BufferMode (NoBuffering), IOMode (WriteMode), hSetBuffering, stdin, stdout, withBinaryFile)
import System.Info (os)
import System.Posix.IO (stdInput, stdOutput)
import System.Posix.Signals (Handler (Catch), installHandler)

import Hat.Client (ExitReason (..))
import Hat.Client.Draw
import Hat.Client.RexArgs (RexTarget (..))
import Hat.Client.Terminfo (readTermCaps)
import Hat.Client.Tty
import Hat.Geometry (Pos (..), Size (..))
import Hat.Model.Options (defaultOptions, optionArray)
import Hat.Rex.Compose
import Hat.Rex.Conn
import Hat.Rex.Control
import Hat.Rex.Data
import Hat.Rex.Log
import Hat.Rex.Mirror (PaneNews (..), mirrorChunk)
import Hat.Rex.Session
import Hat.Rex.Stream (Theme (..), noCarry)
import Hat.Rex.View
import Hat.Server.Render (Frame, blankFrame, diffFrame, fullRedraw, paintDefaults, paintPalette)
import Hat.Server.View (framePeriod)
import Hat.Term.Caps (TtyTerm, createTerm)
import Hat.Term.Cell (Cell)
import Hat.Term.Emulator (Emulator, Screen (..))
import Hat.Term.Emulator qualified as Emu
import Hat.Term.Pty (sigWinch)
import Hat.Transport.Socket (ConnectFailure (..), connectTo)
import Hat.Transport.Wire (DrawOp (..))

-- | An attach that ends before or after it began, or goes on.
type Attempt a = IO (Either ExitReason a)

-- | End an attach with words for the user, some of which may be the
-- server's.
refuse :: Text -> ExitReason
refuse = Rejected . TE.encodeUtf8 . printable

-- | Go on with an attempt's result, or end with why there is none.
andThen :: Attempt a -> (a -> IO ExitReason) -> IO ExitReason
andThen attempt k = attempt >>= either pure k

-- | Attach to a Rex server and show the session's active window until the
-- user detaches, the session ends, or the server is lost.
runRexAttach :: RexTarget -> IO ExitReason
runRexAttach target = do
    inp <- probeTerminal stdInput
    out <- probeTerminal stdOutput
    case diagnoseTerminal inp out of
        Just msg -> pure (refuse msg)
        Nothing -> localDialect `andThen` \dialect -> do
            enc <- getFileSystemEncoding
            path <- B.useAsCStringLen target.socket (GHC.peekCStringLen enc)
            logDir <- lookupEnv "HAT_REX_LOG"
            withLog logDir "control.jsonl" $ \controlLog ->
                fmap (either refuse id) $
                withConnection path "/api/control" "rex.control.v1" $ \ws -> do
                    let control = Logged
                            { conn = ws
                            , record = \dir -> controlLog . controlLine dir }
                    attachSession control target.session `andThen` \(session, effects, early) ->
                        showSession Server { path, logDir } dialect control session effects early

-- | Where the server is, and where the attach is recorded.
data Server = Server
    { path :: FilePath          -- ^ its Unix socket
    , logDir :: Maybe FilePath  -- ^ @HAT_REX_LOG@
    }

-- | A control connection, and where its messages are recorded.
data Logged = Logged
    { conn :: WsConn
    , record :: Direction -> ByteString -> IO ()
    }

-- | Send one control message.
sendControl :: Logged -> Value -> IO ()
sendControl c v = do
    let bs = BL.toStrict (Aeson.encode v)
    c.record ClientToServer bs
    sendText c.conn bs

-- | The next thing from the control connection.
recvControl :: Logged -> IO Received
recvControl c = do
    r <- recvMessage c.conn
    case r of
        GotText bs -> c.record ServerToClient bs
        _ -> pure ()
    pure r

-- | Run with a writer to a file of the directory @HAT_REX_LOG@ names; with
-- no directory the writer does nothing.
withLog :: Maybe FilePath -> FilePath -> ((ByteString -> IO ()) -> IO a) -> IO a
withLog mdir name body = case mdir of
    Nothing -> body (\_ -> pure ())
    Just dir -> do
        createDirectoryIfMissing True dir
        withBinaryFile (dir </> name) WriteMode $ \h -> do
            hSetBuffering h NoBuffering
            body (B.hPut h)

-- | How this terminal is drawn to.
localDialect :: Attempt Dialect
localDialect = do
    mterm <- lookupEnv "TERM"
    colorterm <- lookupEnv "COLORTERM"
    case mterm of
        Just t | not (null t) -> do
            caps <- readTermCaps (T.pack t)
            pure $ either (Left . refuse) (Right . dialectOf) $
                caps >>= \c -> localTerm (T.pack t) c (T.pack <$> colorterm)
        _ -> pure (Left (refuse "TERM is not set"))

-- | This terminal as a hat server with no configuration would open it:
-- from its @TERM@, the capabilities read for it and its @COLORTERM@, under
-- the default @terminal-overrides@ and @terminal-features@.
localTerm :: Text -> [Text] -> Maybe Text -> Either Text TtyTerm
localTerm term caps = createTerm term caps
    (optionArray "terminal-overrides" defaultOptions)
    (optionArray "terminal-features" defaultOptions)

-- | Run with a WebSocket to the server's socket open at a path, closed
-- with a normal goodbye however the action ends. 'Left' says why there is
-- no connection.
withConnection :: FilePath -> String -> ByteString -> (WsConn -> IO a) -> IO (Either Text a)
withConnection path endpoint subprotocol body = connectTo path >>= \case
    Left NoServer -> pure (Left ("no Rex server at " <> T.pack path))
    Left (ConnectFailed why) ->
        pure (Left ("error connecting to " <> T.pack path <> " (" <> T.pack why <> ")"))
    Right sock -> upgraded sock `finally` close sock
  where
    upgraded sock = openWs sock endpoint subprotocol >>= \case
        Left why -> pure (Left ("the Rex server refused the connection: " <> why))
        Right conn -> (Right <$> body conn) `finally` closeWs conn 1000

-- | How a control connection that has ended is reported.
ended :: Received -> ExitReason
ended = \case
    PeerClosed c | not (T.null c.reason) ->
        refuse ("the Rex server closed the connection: " <> c.reason)
    FramingBroken why -> refuse why
    _ -> ServerDied

-- | Greet the server, pick the session and attach to it. Gives the session
-- as its view stands, what that view calls for, and the events that
-- arrived on the way, oldest first.
attachSession :: Logged -> Maybe Text -> Attempt (Session, [Effect], [(Int, Event)])
attachSession control wanted = do
    early <- newIORef []
    let -- The next message that is not an event; events are kept.
        next = recvControl control >>= \case
            GotText bs -> case decodeServerMessage bs of
                Left e -> pure (Left (refuse ("unreadable Rex message: " <> e)))
                Right (EventMessage at ev) -> modifyIORef' early ((at, ev) :) >> next
                Right (UnknownMessage _) -> next
                Right msg -> pure (Right msg)
            GotBinary _ -> next
            other -> pure (Left (ended other))
        call :: Int -> Call -> (Response -> Value -> Either Text a) -> Attempt a
        call n c decode = do
            sendControl control (request n c)
            let await = next >>= \case
                    Right (ResponseMessage r) | r.id == requestId n -> pure $ case r.result of
                        Left why -> Left (refuse (c.method <> ": " <> why))
                        Right v -> either (Left . refuse . ((c.method <> ": ") <>)) Right (decode r v)
                    Right _ -> await
                    Left e -> pure (Left e)
            await
        orEnd :: Attempt a -> (a -> Attempt b) -> Attempt b
        orEnd attempt k = attempt >>= either (pure . Left) k
        checked = either (Left . refuse) Right
    sendControl control (hello platform)
    next `orEnd` \case
        WelcomeMessage w | Right () <- checkWelcome w ->
            call 1 sessionList (const decodeSessionList) `orEnd` \sessions ->
            pure (checked (chooseSession wanted sessions)) `orEnd` \session ->
            call 2 (sessionAttach session.sessionId)
                (\r v -> decodeAttach v >>= attached session.sessionId r.seq)
                `orEnd` \(followed, effects) -> do
                    events <- reverse <$> readIORef early
                    pure (Right (followed, effects, events))
        WelcomeMessage w -> pure (Left (refuse (either id (const "") (checkWelcome w))))
        _ -> pure (Left (refuse "the Rex server did not start with a welcome"))

-- | This system by the protocol's name for it.
platform :: Text
platform = case os of
    "linux" -> "linux"
    "darwin" -> "macos"
    "freebsd" -> "freebsd"
    _ -> "other"

-- | The requests the attach itself makes: @session.list@ and
-- @session.attach@.
attachRequests :: Int
attachRequests = 2

-- | A pane's terminal as a frame finds it.
data PaneShown
    = PaneOpening  -- ^ its snapshot has not come
    | PaneScreen
        (V.Vector (V.Vector Cell))  -- ^ its screen
        (Maybe Pos)                 -- ^ its cursor, where it shows
        (Maybe Theme)               -- ^ the default colours its stream last set
        Program
    | PaneFailed Text  -- ^ why it cannot be shown, for the user
    deriving (Eq, Show)

-- | The program in a terminal.
data Program
    = Running
    | Gone (Maybe Int)  -- ^ with its exit code, where it left one
    deriving (Eq, Show)

-- | What a pane of a window draws: a block that is no terminal says so in
-- its place, as does a terminal that cannot be mirrored; a terminal whose
-- program is gone says so on its last row, in tmux's words for a dead
-- pane. 'Nothing' for a terminal with nothing to draw yet.
paneContent :: Block -> PaneShown -> Maybe PaneContent
paneContent block shown
    | block.creatorName /= Just terminalCreator = Just . Notice $
        "not a terminal: " <> maybe "a block with no creator named" id block.creatorName
    | otherwise = case shown of
        PaneOpening -> Nothing
        PaneFailed why -> Just (Notice why)
        PaneScreen cells cursor theme program -> Just $ Terminal TerminalContent
            { cells = maybe id painted theme cells
            , cursor
            , footer = case program of
                Running -> Nothing
                Gone (Just code) -> Just ("Pane is dead (status " <> T.pack (show code) <> ")")
                Gone Nothing -> Just "Pane is dead" }
  where
    painted th = paintPalette th.palette . paintDefaults (th.foreground, th.background)

-- | A pane's terminal as its stream has left it.
data PaneLive
    = Opening
    | Live Emulator (Maybe Theme) Program
        -- ^ as 'PaneScreen' has them
    | Failed Text

-- | A pane being mirrored: its thread, and what passes between it and the
-- thread following the session.
data MirroredPane = MirroredPane
    { thread :: Async ()
    , live :: TVar PaneLive
    , ticket :: TicketSlot
    }

-- | Where a pane finds the answer to the @data.connect@ made for it: the
-- ticket with the request's number, or why there is none.
type TicketSlot = TMVar (Either Text (Int, Ticket))

-- | What the thread following the session waits on.
data Inbox
    = ServerSaid ServerMessage
    | ControlEnded ExitReason
    | WantsTicket BlockId TicketSlot
        -- ^ the pane with this slot needs its stream opened again

-- | What a request under way will be answered with.
data Awaited
    = AwaitView
    | AwaitTicket TicketSlot Int  -- ^ for a pane, by the request of a number

-- | Draw the session's active window and follow the session until
-- something ends the attach.
showSession
    :: Server -> Dialect -> Logged -> Session -> [Effect] -> [(Int, Event)] -> IO ExitReason
showSession server dialect control session0 effects0 early = do
    size <- newTVarIO =<< ttySize
    -- Bumped by whatever changes what a frame would show.
    dirty <- newTVarIO (1 :: Int)
    shown <- newTVarIO session0
    panes <- newTVarIO (Map.empty :: Map BlockId MirroredPane)
    inbox <- newTQueueIO
    requests <- newIORef attachRequests
    awaited <- newIORef (Map.empty :: Map Text Awaited)
    status <- newIORef Nothing
    let touch = modifyTVar' dirty (+ 1)
        onWinch = Catch $ do
            sz <- ttySize
            atomically (writeTVar size sz >> touch)
        sid = followedSession session0
        ask call expecting = do
            n <- atomicModifyIORef' requests (\n -> (n + 1, n + 1))
            modifyIORef' awaited (Map.insert (requestId n) (expecting n))
            sendControl control (request n call)
        perform = \case
            FetchView -> ask (sessionView sid) (const AwaitView)
            OpenStream bid -> do
                pane <- openPane server (atomically touch)
                    (atomically . writeTQueue inbox . WantsTicket bid) bid
                atomically (modifyTVar' panes (Map.insert bid pane))
                ask (dataConnect sid bid) (AwaitTicket pane.ticket)
            -- Waits for the pane's connection to be closed: the server
            -- gives a client one stream of a block at a time.
            CloseStream bid -> do
                gone <- atomically (stateTVar panes (\m -> (Map.lookup bid m, Map.delete bid m)))
                forM_ gone (cancel . (.thread))
        -- Take a response: how the session steps, or why the attach ends.
        answer s r = atomicModifyIORef' awaited (\m -> (Map.delete r.id m, Map.lookup r.id m)) >>= \case
            Nothing -> pure (Right (Step s []))
            Just AwaitView -> pure $ case r.result >>= decodeView of
                Left why -> Left (refuse ("session.view: " <> why))
                Right v -> Right (applyView r.seq v s)
            Just (AwaitTicket slot n) -> do
                atomically . writeTMVar slot $
                    (n,) <$> (r.result >>= decodeTicket >>= ticketFromText)
                pure (Right (Step s []))
        follow s = atomically (readTQueue inbox) >>= \case
            ControlEnded why -> pure why
            -- Only for the pane now mirroring the block: one closed since
            -- it asked has no use for a ticket.
            WantsTicket bid slot -> do
                current <- Map.lookup bid <$> readTVarIO panes
                when (fmap (.ticket) current == Just slot)
                    (ask (dataConnect sid bid) (AwaitTicket slot))
                follow s
            ServerSaid (EventMessage at ev) -> advance (applyEvent at ev s)
            ServerSaid (ResponseMessage r) -> answer s r >>= either pure advance
            ServerSaid _ -> follow s
        advance = \case
            SessionOver -> pure SessionEnded
            SessionBroken why -> pure (refuse why)
            Step s effects -> do
                atomically (writeTVar shown s >> touch)
                mapM_ perform effects
                follow s
        reader = recvControl control >>= \case
            GotText bs -> case decodeServerMessage bs of
                Left e -> atomically (writeTQueue inbox
                    (ControlEnded (refuse ("unreadable Rex message: " <> e))))
                Right msg -> atomically (writeTQueue inbox (ServerSaid msg)) >> reader
            GotBinary _ -> reader
            other -> atomically (writeTQueue inbox (ControlEnded (ended other)))
        closePanes = readTVarIO panes >>= mapM_ (cancel . (.thread))
        keys st = do
            bs <- B.hGetSome stdin 4096
            if B.null bs then pure Detached else case detachKeys st bs of
                Nothing -> pure Detached
                Just st' -> keys st'
        draw prev seen = do
            gen <- atomically $ do
                g <- readTVar dirty
                g <$ check (g /= seen)
            sz <- readTVarIO size
            (frame, cursor) <- currentFrame status sz shown panes
            let ops = case prev of
                    Just (psz, pframe) | psz == sz -> diffFrame pframe frame
                    _ -> fullRedraw frame
                at = maybe (CursorAt (Pos 0 0) False) (`CursorAt` True) cursor
            B.hPut stdout (opsToAnsi dialect sz (ops <> [at]))
            threadDelay framePeriod
            draw (Just (sz, frame)) gen
    -- The events that came while attaching are the first to be followed.
    atomically (forM_ early (\(at, ev) -> writeTQueue inbox (ServerSaid (EventMessage at ev))))
    withRawMode $
        bracket_ (B.hPut stdout (enterAltScreen dialect)) (B.hPut stdout (leaveAltScreen dialect)) $
        bracket (installHandler sigWinch onWinch Nothing)
                (\old -> installHandler sigWinch old Nothing) $ \_ ->
        withAsync reader $ \_ ->
            either id (either id id) <$>
                race ((mapM_ perform effects0 >> follow session0) `finally` closePanes)
                    (race (keys AwaitingKey) (draw Nothing 0))

-- | The frame for the session as it stands, and where the cursor shows.
-- The status rows are kept from one frame to the next while nothing they
-- draw has changed.
currentFrame
    :: IORef (Maybe ((Int, View, Map BlockId Text), [V.Vector Cell]))
    -> Size -> TVar Session -> TVar (Map BlockId MirroredPane) -> IO (Frame, Maybe Pos)
currentFrame statusMemo sz shown panes = do
    session <- readTVarIO shown
    mirrored <- readTVarIO panes
    let view = heldView session
        key = (fromIntegral sz.cols, view, paneTitles session)
    status <- readIORef statusMemo >>= \case
        Just (k, rows) | k == key -> pure rows
        _ -> do
            let rows = statusRows (fromIntegral sz.cols) view (paneTitles session)
            rows <$ writeIORef statusMemo (Just (key, rows))
    case activeWindowOf view of
        Nothing -> pure (blankFrame sz, Nothing)
        Just win -> do
            contents <- forM (shownBlocks win) $ \b -> do
                state <- maybe (pure PaneOpening) paneShown (Map.lookup b.blockId mirrored)
                pure (maybe [] (\c -> [(b.blockId, c)]) (paneContent b state))
            pure (rexFrame sz status win (Map.fromList (concat contents)))

-- | A pane's terminal now.
paneShown :: MirroredPane -> IO PaneShown
paneShown pane = readTVarIO pane.live >>= \case
    Opening -> pure PaneOpening
    Failed why -> pure (PaneFailed why)
    Live emu theme program -> do
        scr <- Emu.snapshot emu
        pure (PaneScreen scr.cells
            (if scr.cursorVisible then Just scr.cursor else Nothing) theme program)

-- | How a pane's stream left off.
data StreamFate
    = PaneClosed  -- ^ nothing more will come of the pane
    | Reopen      -- ^ a new stream can be asked for

-- | Start mirroring a pane's terminal. The pane waits for a ticket, opens
-- the stream it is for and follows it; it calls the first action whenever
-- what it shows has changed, and the second, with its ticket slot, when it
-- needs another ticket, which it does when a stream that had begun is cut
-- short. A stream that cannot begin, or cannot be followed, leaves the
-- pane saying why.
openPane :: Server -> IO () -> (TicketSlot -> IO ()) -> BlockId -> IO MirroredPane
openPane server touch askAgain bid = do
    live <- newTVarIO Opening
    ticket <- newEmptyTMVarIO
    let failed why = atomically (writeTVar live (Failed why)) >> touch
        streams = atomically (takeTMVar ticket) >>= \case
            Left why -> failed ("data.connect: " <> why)
            Right (n, t) -> mirrorStream server touch bid live n t >>= \case
                Left why -> failed why
                Right PaneClosed -> pure ()
                Right Reopen -> askAgain ticket >> streams
    thread <- async (handle (\(e :: IOException) -> failed (T.pack (displayException e))) streams)
    pure MirroredPane { thread, live, ticket }

-- | Open a pane's stream with a ticket and follow it to its end, keeping
-- the pane's terminal as the stream leaves it. The number is that of the
-- request the ticket answered, which names the stream's record. 'Left'
-- says why the pane cannot be mirrored.
mirrorStream
    :: Server -> IO () -> BlockId -> TVar PaneLive -> Int -> Ticket -> IO (Either Text StreamFate)
mirrorStream server touch bid live n t =
    withLog server.logDir (name <> ".bin") $ \bytes ->
    withLog server.logDir (name <> ".jsonl") $ \events ->
    fmap join . withConnection server.path "/api/data" "rex.data.terminal.v1" $ \stream -> do
        let note = events . streamLine
            recv = recvMessage stream >>= \r -> r <$ case r of
                GotBinary bs -> bytes bs >> note (StreamMessage (B.length bs))
                PeerClosed c -> note (StreamClosed c)
                ConnectionLost -> note StreamLost
                _ -> pure ()
        sendBinary stream (encodeHello t)
        recvMessage stream >>= \case
            GotBinary reply -> case decodeHandshakeReply reply of
                Left e -> pure (Left e)
                Right (DataReject why) -> pure (Left (rejectText why))
                Right (DataWelcome nonce) -> do
                    note (StreamOpened bid nonce)
                    end <- newIORef Nothing
                    let chunk = recv >>= \case
                            GotBinary bs | B.null bs -> chunk
                                         | otherwise -> pure bs
                            GotText _ -> chunk
                            other -> B.empty <$ writeIORef end (Just other)
                        follow emu carry bs = mirrorChunk nonce emu carry bs >>= \case
                            Left why -> pure (Left why)
                            Right (carry', news) -> do
                                atomically (modifyTVar' live (\l -> foldl told l news))
                                touch
                                next emu carry'
                        next emu carry = recv >>= \case
                            GotBinary bs -> follow emu carry bs
                            GotText _ -> next emu carry
                            other -> pure (streamFate other)
                    Emu.fromSnapshot historyLimit chunk >>= \case
                        Right (emu, leftover) -> do
                            atomically (writeTVar live (Live emu Nothing Running))
                            follow emu noCarry leftover
                        Left e -> readIORef end >>= \ended' -> pure $ case streamFate <$> ended' of
                            Nothing -> Left e
                            Just (Right PaneClosed) -> Right PaneClosed
                            Just (Right Reopen) -> Left "the pane's stream ended before its snapshot came"
                            Just (Left why) -> Left why
            GotText _ -> pure (Left "the Rex server answered the data handshake with text")
            PeerClosed c -> pure (streamFate (PeerClosed c))
            _ -> pure (Left "the pane's data connection was lost during its handshake")
  where
    name = "stream-" <> show n
    -- tmux's default @history-limit@.
    historyLimit = 2000
    told l news = case (l, news) of
        (Live emu _ program, NewTheme theme) -> Live emu (Just theme) program
        (Live emu theme _, ProgramExited code) -> Live emu theme (Gone code)
        _ -> l

-- | What the end of a pane's data connection means for the pane.
streamFate :: Received -> Either Text StreamFate
streamFate = \case
    PeerClosed c -> case streamEnd c of
        PaneGone -> Right PaneClosed
        StreamStale -> Right Reopen
        StreamBroken why -> Left why
    FramingBroken why -> Left why
    _ -> Right Reopen

-- | Where the detach chord stands.
data DetachKeys
    = AwaitingKey
    | AfterPrefix  -- ^ @C-b@ was the last key
    deriving (Eq, Show)

-- | Follow typed bytes for a detach: tmux's @C-b d@, or a bare @q@ while
-- the window is read-only. 'Nothing' once one is typed.
detachKeys :: DetachKeys -> ByteString -> Maybe DetachKeys
detachKeys st bs = case B.uncons bs of
    Nothing -> Just st
    Just (b, rest) -> case (st, b) of
        (AfterPrefix, 0x64) -> Nothing  -- d
        (AfterPrefix, _) -> detachKeys AwaitingKey rest
        (AwaitingKey, 0x02) -> detachKeys AfterPrefix rest  -- C-b
        (AwaitingKey, 0x71) -> Nothing  -- q
        (AwaitingKey, _) -> detachKeys AwaitingKey rest
