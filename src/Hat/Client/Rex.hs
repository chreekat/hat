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
    , paneContent
    ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Control.Concurrent.STM
import Control.Exception (bracket, bracket_, finally)
import Control.Monad (forM, forM_, void, when)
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
import Hat.Micros (Micros (..))
import Hat.Model.Options (defaultOptions, optionArray)
import Hat.Printable (Printable, printable, printed)
import Hat.Rex.Compose
import Hat.Rex.Conn
import Hat.Rex.Control
import Hat.Rex.Data
import Hat.Rex.Log
import Hat.Rex.Mirror (mirrorChunk)
import Hat.Rex.Pane
import Hat.Rex.Session
import Hat.Rex.Stream (Theme (..), noCarry)
import Hat.Rex.View
import Hat.Scope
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

-- | End an attach with words for the user.
refuse :: Printable -> ExitReason
refuse = Rejected . TE.encodeUtf8 . printed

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
        Just msg -> pure (refuse (printable msg))
        Nothing -> localDialect `andThen` \dialect -> do
            enc <- getFileSystemEncoding
            path <- B.useAsCStringLen target.socket (GHC.peekCStringLen enc)
            logDir <- lookupEnv "HAT_REX_LOG"
            withLog logDir "control.jsonl" $ \controlLog ->
                fmap (either (refuse . printable) id) $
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
            pure $ either (Left . refuse . printable) (Right . dialectOf) $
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
        refuse ("the Rex server closed the connection: " <> printable c.reason)
    FramingBroken why -> refuse (printable why)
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
                Left e -> pure (Left (refuse ("unreadable Rex message: " <> printable e)))
                Right (EventMessage at ev) -> modifyIORef' early ((at, ev) :) >> next
                Right (UnknownMessage _) -> next
                Right msg -> pure (Right msg)
            GotBinary _ -> next
            other -> pure (Left (ended other))
        call :: RequestNo -> Call -> (Response -> Value -> Either Text a) -> Attempt a
        call n c decode = do
            sendControl control (request n c)
            let await = next >>= \case
                    Right (ResponseMessage r) | r.id == requestId n -> pure $ case r.result of
                        Left why -> Left (refuse (printable (c.method <> ": " <> why)))
                        Right v -> either (Left . refuse . printable . ((c.method <> ": ") <>)) Right (decode r v)
                    Right _ -> await
                    Left e -> pure (Left e)
            await
        orEnd :: Attempt a -> (a -> Attempt b) -> Attempt b
        orEnd attempt k = attempt >>= either (pure . Left) k
        checked = either (Left . refuse . printable) Right
    sendControl control (hello platform)
    next `orEnd` \case
        WelcomeMessage w | Right () <- checkWelcome w ->
            call (RequestNo 1) sessionList (const decodeSessionList) `orEnd` \sessions ->
            pure (checked (chooseSession wanted sessions)) `orEnd` \session ->
            call (RequestNo 2) (sessionAttach session.sessionId)
                (\r v -> decodeAttach v >>= attached session.sessionId r.seq)
                `orEnd` \(followed, effects) -> do
                    events <- reverse <$> readIORef early
                    pure (Right (followed, effects, events))
        WelcomeMessage w -> pure (Left (refuse (printable (either id (const "") (checkWelcome w)))))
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
attachRequests :: RequestNo
attachRequests = RequestNo 2

-- | What a pane of a window draws: a block that is no terminal says so in
-- its place; a terminal draws as its pane's life has it, from its screen
-- and cursor where it has them yet.
paneContent
    :: Block -> PaneView -> Maybe (V.Vector (V.Vector Cell), Maybe Pos) -> Maybe PaneContent
paneContent block view screen
    | block.creatorName /= Just terminalCreator = Just . Notice $
        "not a terminal: " <> maybe "a block with no creator named" printable block.creatorName
    | otherwise = case (view, screen) of
        (ViewNotice why, _) -> Just (Notice (printable why))
        (ViewTerminal theme footer, Just (cells, cursor)) -> Just $ Terminal TerminalContent
            { cells = maybe id painted theme cells, cursor, footer = printable <$> footer }
        (ViewTerminal _ _, Nothing) -> Nothing
        (ViewNothing, _) -> Nothing
  where
    painted th = paintPalette th.palette . paintDefaults (th.foreground, th.background)

-- | A pane being mirrored.
data MirroredPane = MirroredPane
    { opening :: Int
        -- ^ which opening of a pane this is, of all the attach has made:
        -- what is said to a pane names it, and is dropped once the pane
        -- is closed
    , life :: TVar PaneState
    , terminal :: TVar (Maybe Emulator)
        -- ^ the terminal of the stream 'terminalOf' its life names
    , streaming :: IORef (Maybe Task)  -- ^ its latest stream's thread
    }

-- | What the thread following the session waits on: everything that
-- happens to the attach comes to it here, the ends of the attach's other
-- threads included.
data Inbox
    = ServerSaid ServerMessage
    | AttachEnded ExitReason
    | PaneSaid BlockId Int PaneEvent  -- ^ to the pane of that block and opening
    | PaneBorn BlockId Int StreamNo Emulator
        -- ^ to the pane of that block and opening: that stream's
        -- snapshot came, and the terminal born of it
    | AnswerOverdue AskNo

-- | What a request under way will be answered with.
data Awaited
    = AwaitView
    | AwaitSessions
    | AwaitTicket BlockId Int RequestNo
        -- ^ for the pane of that block and opening, by the request of
        -- that number

-- | Draw the session's active window and follow the session until
-- something ends the attach. Every thread but the three raced at the end
-- runs in one scope and tells this one of its end.
showSession
    :: Server -> Dialect -> Logged -> Session -> [Effect] -> [(Int, Event)] -> IO ExitReason
showSession server dialect control session0 effects0 early = withScope $ \scope -> do
    size <- newTVarIO =<< ttySize
    -- Bumped by whatever changes what a frame would show.
    dirty <- newTVarIO (1 :: Int)
    shown <- newTVarIO session0
    panes <- newTVarIO (Map.empty :: Map BlockId MirroredPane)
    inbox <- newTQueueIO
    requests <- newIORef attachRequests
    openings <- newIORef (0 :: Int)
    awaited <- newIORef (Map.empty :: Map Text Awaited)
    status <- newIORef Nothing
    let touch = modifyTVar' dirty (+ 1)
        onWinch = Catch $ do
            sz <- ttySize
            atomically (writeTVar size sz >> touch)
        sid = followedSession session0
        tell = atomically . writeTQueue inbox
        ask call expecting = do
            n <- atomicModifyIORef' requests (\(RequestNo k) -> (RequestNo (k + 1), RequestNo (k + 1)))
            modifyIORef' awaited (Map.insert (requestId n) (expecting n))
            sendControl control (request n call)
        after (Micros wait) what = void (forkIn scope waitEnded (threadDelay wait >> what))
        waitEnded = \case
            Died why -> tell (AttachEnded (refuse ("a wait of the attach failed: " <> printable why)))
            Returned -> pure ()
            Stopped -> pure ()
        -- Carry out what a pane's life calls for.
        act bid pane = \case
            AskTicket -> ask (dataConnect sid bid) (AwaitTicket bid pane.opening)
            StartStream k n ticket -> do
                let say = tell . PaneSaid bid pane.opening
                    born = tell . PaneBorn bid pane.opening k
                task <- forkIn scope (say . ThreadEnded) $
                    mirrorStream server (atomically touch) say born bid n ticket
                writeIORef pane.streaming (Just task)
            -- Waits for the stream's connection to be closed: the server
            -- gives a client one stream of a block at a time.
            StopStream -> readIORef pane.streaming >>= mapM_ stopTask
            SettleAfter k wait -> after wait (tell (PaneSaid bid pane.opening (Settled k)))
            RetryAfter k wait -> after wait (tell (PaneSaid bid pane.opening (RetryDue k)))
            DeadlineAfter k for wait -> after wait (tell (PaneSaid bid pane.opening (DeadlineDue k for)))
        -- Tell a pane what happened to it. The terminal born of a
        -- stream's snapshot becomes the pane's in the step that makes
        -- the pane's screen that stream's.
        happened bid pane born event = do
            effects <- atomically $ do
                (life, effects) <- (`step` event) <$> readTVar pane.life
                writeTVar pane.life life
                forM_ born $ \(k, emu) ->
                    when (terminalOf life == Just k) (writeTVar pane.terminal (Just emu))
                effects <$ touch
            mapM_ (act bid pane) effects
        toPane bid opening born event = do
            current <- Map.lookup bid <$> readTVarIO panes
            forM_ current $ \pane -> when (pane.opening == opening) (happened bid pane born event)
        perform = \case
            FetchView -> ask (sessionView sid) (const AwaitView)
            ListSessions -> ask sessionList (const AwaitSessions)
            OpenStream bid -> do
                opening <- atomicModifyIORef' openings (\n -> (n + 1, n + 1))
                pane <- MirroredPane opening <$> newTVarIO (fst opened) <*> newTVarIO Nothing <*> newIORef Nothing
                atomically (modifyTVar' panes (Map.insert bid pane))
                mapM_ (act bid pane) (snd opened)
            CloseStream bid -> do
                gone <- atomically (stateTVar panes (\m -> (Map.lookup bid m, Map.delete bid m)))
                forM_ gone (\pane -> happened bid pane Nothing Unshown)
            ExpectAnswer n wait -> after wait (tell (AnswerOverdue n))
        -- Take a response: how the session steps.
        answer s r = atomicModifyIORef' awaited (\m -> (Map.delete r.id m, Map.lookup r.id m)) >>= \case
            Nothing -> pure (Step s [])
            Just AwaitView -> pure $ case r.result >>= decodeView of
                Left why -> viewFailed why s
                Right v -> applyView r.seq v s
            Just AwaitSessions -> pure (applySessions (r.result >>= decodeSessionList) s)
            Just (AwaitTicket bid opening n) -> do
                toPane bid opening Nothing $ case r.result >>= decodeTicket >>= ticketFromText of
                    Left why -> TicketRefused why
                    Right ticket -> TicketCame n ticket
                pure (Step s [])
        follow s = atomically (readTQueue inbox) >>= \case
            AttachEnded why -> pure why
            PaneSaid bid opening event -> toPane bid opening Nothing event >> follow s
            PaneBorn bid opening k emu -> toPane bid opening (Just (k, emu)) SnapshotCame >> follow s
            AnswerOverdue n -> advance (unanswered n s)
            ServerSaid (EventMessage at ev) -> advance (applyEvent at ev s)
            ServerSaid (ResponseMessage r) -> answer s r >>= advance
            ServerSaid _ -> follow s
        advance = \case
            SessionOver -> pure SessionEnded
            SessionBroken why -> pure (refuse (printable why))
            Step s effects -> do
                atomically (writeTVar shown s >> touch)
                mapM_ perform effects
                follow s
        reader = recvControl control >>= \case
            GotText bs -> case decodeServerMessage bs of
                Left e -> tell (AttachEnded (refuse ("unreadable Rex message: " <> printable e)))
                Right msg -> tell (ServerSaid msg) >> reader
            GotBinary _ -> reader
            other -> tell (AttachEnded (ended other))
        -- The reader says for itself why the connection ended; an end it
        -- did not see coming is said for it.
        readerEnded = \case
            Died why -> tell . AttachEnded . refuse $
                "reading the Rex server's messages failed: " <> printable why
            Returned -> pure ()
            Stopped -> pure ()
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
                (\old -> installHandler sigWinch old Nothing) $ \_ -> do
            _ <- forkIn scope readerEnded reader
            either id (either id id) <$>
                race (mapM_ perform effects0 >> follow session0)
                    (race (keys AwaitingKey) (draw Nothing 0))

-- | The frame for the session as it stands, and where the cursor shows.
-- The status rows are kept from one frame to the next while nothing they
-- draw has changed.
currentFrame
    :: IORef (Maybe ((Int, View, Map BlockId Printable), [V.Vector Cell]))
    -> Size -> TVar Session -> TVar (Map BlockId MirroredPane) -> IO (Frame, Maybe Pos)
currentFrame statusMemo sz shown panes = do
    session <- readTVarIO shown
    mirrored <- readTVarIO panes
    let view = heldView session
        titles = printable <$> paneTitles session
        key = (fromIntegral sz.cols, view, titles)
    status <- readIORef statusMemo >>= \case
        Just (k, rows) | k == key -> pure rows
        _ -> do
            let rows = statusRows (fromIntegral sz.cols) view titles
            rows <$ writeIORef statusMemo (Just (key, rows))
    case activeWindowOf view of
        Nothing -> pure (blankFrame sz, Nothing)
        Just win -> do
            contents <- forM (shownBlocks win) $ \b -> do
                content <- case Map.lookup b.blockId mirrored of
                    Nothing -> pure (paneContent b ViewNothing Nothing)
                    Just pane -> do
                        (life, emu) <- atomically ((,) <$> readTVar pane.life <*> readTVar pane.terminal)
                        screen <- forM emu $ \e -> do
                            scr <- Emu.snapshot e
                            pure (scr.cells, if scr.cursorVisible then Just scr.cursor else Nothing)
                        pure (paneContent b (paneView life) screen)
                pure (maybe [] (\c -> [(b.blockId, c)]) content)
            pure (rexFrame sz status win (Map.fromList (concat contents)))

-- | Run one stream of a pane's terminal: open a data connection with a
-- ticket, mirror what comes into a terminal of its own, and say each
-- thing that happens to the pane. It decides nothing: it returns when the
-- connection has ended or cannot be followed, having said which. The
-- first action is called whenever the terminal has changed, and the third
-- with the terminal born of the snapshot, in place of saying that the
-- snapshot came. The number is that of the request the ticket answered,
-- which names the stream's record.
mirrorStream
    :: Server -> IO () -> (PaneEvent -> IO ()) -> (Emulator -> IO ()) -> BlockId -> RequestNo -> Ticket
    -> IO ()
mirrorStream server touch say born bid n ticket =
    withLog server.logDir (name <> ".bin") $ \bytes ->
    withLog server.logDir (name <> ".jsonl") $ \events ->
    (>>= either (say . HandshakeBroken) pure) .
    withConnection server.path "/api/data" "rex.data.terminal.v1" $ \stream -> do
        let note = events . streamLine
            recv = recvMessage stream >>= \r -> r <$ case r of
                GotBinary bs -> bytes bs >> note (StreamMessage (B.length bs))
                PeerClosed c -> note (StreamClosed c)
                ConnectionLost -> note StreamLost
                _ -> pure ()
            -- The next bytes of the stream, or how the connection ended.
            more = recv >>= \case
                GotBinary bs | B.null bs -> more
                             | otherwise -> pure (Right bs)
                GotText _ -> more
                PeerClosed c -> pure (Left (ClosedByServer c))
                ConnectionLost -> pure (Left Lost)
                FramingBroken why -> pure (Left (Garbled why))
        sendBinary stream (encodeHello ticket)
        recvMessage stream >>= \case
            GotBinary reply -> case decodeHandshakeReply reply of
                Left e -> say (HandshakeBroken e)
                Right (DataReject why) -> say (Refused why)
                Right (DataWelcome nonce) -> do
                    say Welcomed
                    note (StreamOpened bid nonce)
                    end <- newIORef Nothing
                    let -- Once the stream has ended it is not read again.
                        chunk = readIORef end >>= \case
                            Just _ -> pure B.empty
                            Nothing -> more >>= \case
                                Right bs -> pure bs
                                Left how -> B.empty <$ writeIORef end (Just how)
                        follow emu carry bs = mirrorChunk nonce emu carry bs >>= \case
                            Left why -> say (Unfollowable why)
                            Right (carry', news) -> do
                                mapM_ (say . News) news
                                touch
                                more >>= either (say . ConnectionEnded) (follow emu carry')
                    Emu.fromSnapshot historyLimit chunk >>= \case
                        Right (emu, leftover) -> do
                            born emu
                            follow emu noCarry leftover
                        Left e -> readIORef end >>= say . maybe (SnapshotUndecodable e) ConnectionEnded
            GotText _ -> say (HandshakeBroken "the Rex server answered the data handshake with text")
            PeerClosed c -> say (ConnectionEnded (ClosedByServer c))
            ConnectionLost -> say (ConnectionEnded Lost)
            FramingBroken why -> say (ConnectionEnded (Garbled why))
  where
    name = "stream-" <> T.unpack (requestId n)
    -- tmux's default @history-limit@.
    historyLimit = 2000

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
