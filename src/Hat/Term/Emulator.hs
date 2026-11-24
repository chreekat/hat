{-# LANGUAGE StrictData #-}
{-# LANGUAGE MultiWayIf #-}

-- | The terminal emulator: libghostty-vt wrapped behind a narrow interface
-- (bug 17). The event/mode vocabulary and the pure byte-synthesizers live in
-- "Hat.Term.Emulator.Types".
--
-- libghostty owns the grid and the scrollback internally, so there is no cell
-- cache and no scrollback 'Seq' here: 'snapshot' reads the live grid back
-- through the scalar shim on demand, and history is read from libghostty's
-- HISTORY point tag. Each pane is touched by one thread at a time; an internal
-- lock also makes the terminal-touching operations safe to call concurrently.
module Hat.Term.Emulator
    ( Emulator
    , Event (..)
    , PropKind (..)
    , OscColorTarget (..)
    , OscTerm (..)
    , Screen (..)
    , Modes (..)
    , VtModes (..)
    , vtModes
    , MouseMode (..)
    , CursorKey (..)
    , KeyPress (..)
    , KeyModes (..)

    , keyModeReplayBytes
    , carriedDecModes
    , decModeReplayBytes
    , decModes
    , newEmulator
    , fromSnapshot
    , feedMirror
    , clone
    , repaintedCopy
    , feed
    , HostPolicy (..)
    , defaultHostPolicy
    , setHostPolicy
    , setTitle
    , pushTitle
    , popTitle
    , titleStack
    , setTitleStack
    , encodeKey
    , encodeKeyPress
    , keyModes
    , resize
    , resizeTracking
    , snapshot
    , snapshotWithGens
    , screenPainted
    , cursorState
    , appCursor
    , currentPen
    , modes
    , onAlternateScreen
    , Rgb
    , appCursorColour
    , appDefaultColours
    , paletteOverrides
    , setPaletteDefaults
    , bracketedPaste
    , keypadMode
    , mouseEncoding
    , screenLink
    , modeReplayBytes
    , restoreBytes
    , restorePainted
    , paintLineBytes
    , cellSgr
    , seedScrollback
    , title
    , scrollbackLength
    , scrollbackLine
    , scrollbackPainted
    , scrollbackLineWrapped
    , scrollbackLineText
    , screenRowWrapped
    , setScrollbackLimit
    , clearScrollback
    , trimHistoryBelowCursor
    , screenRowText
    , screenCell
    , rawGrid
    , cursorPendingWrap
    ) where

import Control.Concurrent.Async (asyncWithUnmask, wait, waitSTM)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (bracket, evaluate, finally, mask, onException, uninterruptibleMask_)
import Control.Monad (filterM, forM, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BU
import Data.Char (chr)
import Data.IORef
import Data.Maybe (fromMaybe)
import System.IO.Unsafe (unsafePerformIO)
import Data.List (dropWhileEnd, intersperse)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector.Storable qualified as VS
import Data.Vector qualified as V
import Foreign
import Foreign.Concurrent qualified as FC
import Foreign.C.Types
import System.Mem.Weak (Weak)

import Hat.Geometry
import Hat.Intern (shareVals)
import Hat.Term.Cell
import Hat.Term.Emulator.History
import Hat.Term.Emulator.Types
import Hat.Term.Ghostty
import Hat.Term.HostProtocol
import Hat.Term.RawGrid qualified as Raw

-- | Per-emulator cell intern table; see 'peekShimCell'.
type CellIntern = IORef (Map Cell (Weak Cell))

data Emulator = Emulator
    { term    :: ForeignPtr CTerm
        -- ^ owns the libghostty terminal; freed by a finalizer once unreachable
    , lock    :: MVar ()
        -- ^ serializes terminal-touching operations so a reader observes the
        --   grid only between them
    , history :: IORef History
    , state   :: IORef EmulatorState
    , cellIntern :: CellIntern
        -- ^ shared representatives for cells read out of libghostty
    , render  :: Ptr CRender
        -- ^ render-state bundle for 'snapshot'; freed by 'term's finalizer
    , gridCache :: IORef GridCache
        -- ^ last snapshot's rows, reused for rows the render state reports clean
    , snapBuf :: IORef SnapBuf
        -- ^ staging buffer for 'snapshot'; see 'withSnapBuf'
    , palette :: IORef PaletteDefaults
    , colours :: IORef ColourMemo
    }

-- | The program's colours as last read from the terminal, each kept until
-- bytes fed since could have changed it ('colourBytes').
data ColourMemo = ColourMemo
    { midSequence :: Bool  -- ^ the bytes fed so far end inside an OSC sequence or an escape
    , defaults :: Maybe (Maybe Rgb, Maybe Rgb)  -- ^ see 'appDefaultColours'
    , overrides :: Maybe (Map Int Rgb)  -- ^ see 'paletteOverrides'
    , cursorColour :: Maybe (Maybe Rgb)  -- ^ see 'appCursorColour'
    }

-- | Nothing kept, outside any sequence.
noColours :: ColourMemo
noColours = ColourMemo
    { midSequence = False, defaults = Nothing, overrides = Nothing, cursorColour = Nothing }

-- | Whether bytes fed after earlier ones (ending inside a sequence when
-- @mid@) can change the program's colours, which only an OSC sequence
-- (@ESC ]@, C1 @OSC@) or a full reset (@ESC c@) does; and whether they
-- end inside such a sequence.
colourBytes :: Bool -> ByteString -> (Bool, Bool)
colourBytes mid bs
    | not mid && B.notElem 0x1b bs && B.notElem 0x9d bs = (False, False)
    | otherwise =
        let (touched, end) = B.foldl' step (mid, if mid then InOsc else Ground) bs
        in (touched, end /= Ground)
  where
    step (touched, st) w = case (st, w) of
        (_, 0x9d) -> (True, InOsc)
        (Ground, 0x1b) -> (touched, Esc)
        (Ground, _) -> (touched, Ground)
        (Esc, 0x5d) -> (True, InOsc)  -- ]
        (Esc, 0x63) -> (True, Ground)  -- c
        (Esc, 0x1b) -> (touched, Esc)
        (Esc, _) -> (touched, Ground)
        (InOsc, 0x07) -> (touched, Ground)
        (InOsc, 0x9c) -> (touched, Ground)
        (InOsc, 0x1b) -> (touched, OscEsc)
        (InOsc, _) -> (touched, InOsc)
        (OscEsc, 0x5c) -> (touched, Ground)  -- ST
        (OscEsc, 0x5d) -> (True, InOsc)
        (OscEsc, 0x63) -> (True, Ground)
        (OscEsc, 0x1b) -> (touched, Esc)
        (OscEsc, _) -> (touched, Ground)

-- | Where 'colourBytes' is in the escape grammar.
data ColourScan = Ground | Esc | InOsc | OscEsc
    deriving (Eq)

-- | Note bytes about to reach the terminal: forget whatever colours they
-- can change.
noteColourBytes :: Emulator -> ByteString -> IO ()
noteColourBytes e bs = modifyIORef' e.colours $ \c ->
    let (touched, mid) = colourBytes c.midSequence bs
    in if touched then noColours { midSequence = mid } else c { midSequence = mid }

-- | The terminal's own default palette, and the entries hat last laid
-- over it. See 'setPaletteDefaults'.
data PaletteDefaults = PaletteDefaults
    { builtin :: Maybe ByteString  -- ^ 768 bytes, read before the first change
    , applied :: Map Int Rgb
    }

-- | A colour's red, green and blue.
type Rgb = (Word8, Word8, Word8)

-- | Last snapshot's rows with their generation stamps ('rows' and 'gens'
-- always the same length). See 'snapshotWithGens'.
data GridCache = GridCache
    { rows    :: V.Vector (V.Vector Cell)
    , gens    :: V.Vector Int
    }

-- | The next generation stamp, shared by every emulator in the process.
generations :: IORef Int
generations = unsafePerformIO (newIORef 0)
{-# NOINLINE generations #-}

-- | Pinned staging area the shim fills on each snapshot, kept across calls.
data SnapBuf = SnapBuf
    { buf :: ForeignPtr Word8
    , cap :: Int
    }

-- | The Haskell-side state libghostty does not hold: the color-scheme
-- subscription hat tracks itself (?2031, not fed to the terminal), the pane
-- title (hat takes OSC 0\/2 out of the stream), the extended-key mode the app
-- asked for, the cursor state tmux reports, the host policy the server last
-- set, and the two cross-chunk scrubber states for tmux passthrough and the
-- host sequences.
data EmulatorState = EmulatorState
    { colorSub    :: Bool
    , cursorModel :: CursorModel
    , title       :: Text
    , titles      :: [Text]  -- ^ the title stack, top first; see 'pushTitle'
    , keyRequest  :: Int  -- ^ the app's last @CSI > 4 ; n m@: 0, 1 or 2
    , policy      :: HostPolicy
    , passthrough :: PassState
    , hostCarry   :: HostCarry
    , output      :: [ByteString]  -- ^ write_pty callback bytes, reversed
    , events      :: [Event]       -- ^ bell callback events, reversed
    }

-- | The policy a fresh emulator starts with: tmux's defaults.
defaultHostPolicy :: HostPolicy
defaultHostPolicy = HostPolicy
    { allowAltScreen = True, scrollOnClear = True, bufferSize = 1048576, cursorStyle = 0 }

newEmulator :: Size -> Int -> IO Emulator
newEmulator sz limit = do
    -- libghostty's max_scrollback is a byte budget, not a row count, so the
    -- history's rows are counted beside it ('History'). A retained row
    -- costs ~13 bytes per column, and the budget is fixed at creation while a
    -- resize can widen the grid, so provision each row from the wider of the
    -- creation width and a zoom allowance — the byte cap must never starve the
    -- row cap.
    let perRow = max 4096 (fromIntegral sz.cols * 20)
        budget = max 65536 (fromIntegral limit * perRow) :: CSize
    t <- c_new (fromIntegral sz.cols) (fromIntegral sz.rows) budget
    if t == nullPtr then error "ghostty_terminal_new failed" else pure ()
    wrapTerminal t (newHistory limit) freshState
        PaletteDefaults { builtin = Nothing, applied = Map.empty }
        noColours

-- | The Haskell-side state of a terminal nothing has been fed to.
freshState :: EmulatorState
freshState = EmulatorState
    { colorSub = False
    , cursorModel = defaultCursorModel
    , title = ""
    , titles = []
    , keyRequest = 0
    , policy = defaultHostPolicy
    , passthrough = Outside ""
    , hostCarry = HostCarry ""
    , output = []
    , events = []
    }

-- | An emulator born from a libghostty snapshot at the head of a byte
-- stream, for mirroring a terminal that lives elsewhere ('feedMirror').
-- Takes the history limit and an action yielding the stream's next chunk,
-- empty at its end; gives the emulator and the bytes already read past the
-- snapshot. The snapshot's length is the decoder's to find, so a stream
-- that ends or goes wrong inside it is a 'Left'. The Haskell-side state
-- starts fresh: a snapshot carries none of it.
fromSnapshot :: Int -> IO ByteString -> IO (Either Text (Emulator, ByteString))
fromSnapshot limit nextChunk = do
    wanted <- newEmptyTMVarIO     -- the decoder is out of bytes
    supplied <- newEmptyTMVarIO   -- its next chunk
    abandoned <- newTVarIO False
    pending <- newIORef B.empty   -- supplied, not yet handed to the decoder
    handed <- newIORef (0 :: Int)
    -- Runs inside the decoder's foreign call, so it waits only in STM: the
    -- stream itself is read by the calling thread, which stays cancellable.
    let reader _ buf cap outRead = do
            have <- readIORef pending
            chunk <- if not (B.null have) then pure (Just have) else do
                atomically (putTMVar wanted ())
                atomically $ (Just <$> takeTMVar supplied)
                    `orElse` (readTVar abandoned >>= check >> pure Nothing)
            case chunk of
                Nothing -> pure 0
                Just c -> do
                    let (now, later) = B.splitAt (fromIntegral cap) c
                    BU.unsafeUseAsCStringLen now $ \(p, n) -> copyBytes buf (castPtr p) n
                    poke outRead (fromIntegral (B.length now))
                    writeIORef pending later
                    modifyIORef' handed (+ B.length now)
                    pure 1
        decode = bracket (wrapReader reader) freeHaskellFunPtr $ \fn ->
            alloca $ \consumedP -> do
                t <- c_decode fn nullPtr consumedP
                (t,) . fromIntegral <$> (if t == nullPtr then pure 0 else peek consumedP)
        -- Supply chunks until the decoder is done, keeping what was supplied.
        serve worker chunks = do
            next <- atomically $
                (Left <$> waitSTM worker) `orElse` (Right <$> takeTMVar wanted)
            case next of
                Left done -> pure (done, reverse chunks)
                Right () -> do
                    c <- nextChunk
                    atomically (putTMVar supplied c)
                    serve worker (c : chunks)
        -- Not to be interrupted: the decoder, told to give up, ends at its
        -- next read, and what it made by then has no other owner.
        giveUp worker = uninterruptibleMask_ $ do
            atomically (writeTVar abandoned True)
            (t, _) <- wait worker
            unless (t == nullPtr) (c_free t)
    -- Masked from the decoder's start to the terminal's wrapping, but for
    -- the serving: however this thread is stopped, the decoder is told to
    -- give up and what it made is freed.
    mask $ \restore -> do
        worker <- asyncWithUnmask (\unmask -> unmask decode)
        ((t, consumed), chunks) <- restore (serve worker []) `onException` giveUp worker
        given <- readIORef handed
        if | t == nullPtr && any B.null chunks ->
               pure (Left "the terminal stream ended inside its snapshot")
           | t == nullPtr ->
               pure (Left "libghostty-vt cannot decode the terminal's snapshot")
           | consumed > given -> do
               c_free t
               pure (Left "the snapshot decoder read past the bytes it was given")
           | otherwise -> do
               e <- wrapTerminal t (newHistory limit) freshState
                   PaletteDefaults { builtin = Nothing, applied = Map.empty }
                   noColours
               alt <- c_get t dataActiveScreen
               if alt == screenAlternate
                   then modifyIORef' e.history (\h -> h { primary = ResizedUnseen })
                   else holdAllHistory e t
               pure (Right (e, B.drop consumed (B.concat chunks)))

-- | Feed a mirrored terminal's output as it is: no host-protocol scrubbing,
-- and whatever the terminal would answer is dropped, since the terminal
-- being mirrored has answered its program already.
feedMirror :: Emulator -> ByteString -> IO ()
feedMirror e bs = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    noteColourBytes e bs
    feedBytes t bs
    reconcileHistory e t
    modifyIORef' e.state $ \s -> s { output = [], events = [] }

-- | An independent copy of the emulator as it stands: the same grid, history
-- and state, which later output to either never reaches the other.
-- 'Nothing' when libghostty cannot snapshot the terminal.
clone :: Emulator -> IO (Maybe Emulator)
clone e = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    c <- c_clone t
    if c == nullPtr
        then pure Nothing
        else do
            h <- readIORef e.history
            s <- readIORef e.state
            pal <- readIORef e.palette
            cm <- readIORef e.colours
            Just <$> wrapTerminal c h s { output = [], events = [] } pal cm

-- | A fresh emulator holding the history and screen repainted from their
-- cells, soft wraps and the cursor included, with none of the program's
-- other state: a copy for when 'clone' cannot snapshot the terminal.
repaintedCopy :: Emulator -> IO Emulator
repaintedCopy e = do
    scr <- snapshot e
    hsize <- scrollbackLength e
    limit <- (.limit) <$> readIORef e.history
    sb <- mapM (\i -> fromMaybe V.empty <$> scrollbackLine e i) [0 .. hsize - 1]
    wraps <- (<>) <$> mapM (scrollbackLineWrapped e) [0 .. hsize - 1]
        <*> mapM (screenRowWrapped e) [0 .. V.length scr.cells - 1]
    c <- newEmulator scr.size (max limit hsize)
    let sx = fromIntegral scr.size.cols
        rows = zip (sb <> V.toList scr.cells) wraps
        -- A wrapped row is painted out to the last column, so the next row's
        -- first character wraps onto a new row as it did.
        painted (row, wrapped) = paintLineBytes row <> "\ESC[0m" <> if wrapped
            then B8.replicate (sx - length (rtrimBlank (V.toList row))) ' '
            else "\r\n"
        body = B.concat (map painted rows)
        trimmed = fromMaybe body (B.stripSuffix "\r\n" body)
        home = "\ESC[" <> B8.pack (show (scr.cursor.row + 1)) <> ";"
            <> B8.pack (show (scr.cursor.col + 1)) <> "H"
    c <$ feed c ("\ESC[0m" <> trimmed <> home)

-- | Take ownership of a libghostty terminal as an 'Emulator' starting from
-- the given history, state, palette defaults and colour memo.
wrapTerminal
    :: Ptr CTerm -> History -> EmulatorState -> PaletteDefaults -> ColourMemo
    -> IO Emulator
wrapTerminal t h0 st0 pal0 cm0 = do
    lk <- newMVar ()
    hr <- newIORef h0
    st <- newIORef st0

    writePtyW <- wrapWritePty $ \_ _ p n -> do
        bs <- B.packCStringLen (castPtr p, fromIntegral n)
        modifyIORef' st $ \s -> s { output = bs : s.output }
    bellW <- wrapBell $ \_ _ ->
        modifyIORef' st $ \s -> s { events = Bell : s.events }
    _ <- c_set t optWritePty (castFunPtrToPtr writePtyW)
    _ <- c_set t optBell (castFunPtrToPtr bellW)

    rp <- c_render_new

    -- Free the terminal, the render bundle, and both callback FunPtrs once the
    -- emulator is unreachable, so a closed pane leaks none of them.
    fp <- FC.newForeignPtr t $ do
        c_free t
        c_render_free rp
        freeHaskellFunPtr writePtyW
        freeHaskellFunPtr bellW
    ci <- newIORef Map.empty
    gc <- newIORef GridCache { rows = V.empty, gens = V.empty }
    sb0 <- mallocForeignPtrBytes 0
    sb <- newIORef SnapBuf { buf = sb0, cap = 0 }
    pal <- newIORef pal0
    cm <- newIORef cm0
    pure Emulator
        { term = fp, lock = lk, history = hr, state = st, cellIntern = ci
        , render = rp, gridCache = gc, snapBuf = sb, palette = pal, colours = cm }

-- | Feed pty output into the emulator; returns what happened. The
-- host-protocol scrubbers (tmux passthrough, the title, rename, clipboard and
-- key-mode sequences, the OSC 10\/11 and DEC 2031 queries hat answers, OSC
-- 9\/777 notifications) run here as pure byte-scanning above the grid engine,
-- under the policy last set by 'setHostPolicy', and only the leftover bytes
-- reach libghostty. libghostty's own write_pty\/bell callbacks land the
-- 'Output' (CPR\/DA replies) and 'Bell' events.
feed :: Emulator -> ByteString -> IO [Event]
feed e bs0 = withMVar e.lock $ \_ -> do
    s0 <- readIORef e.state
    let (pass1, depassed, passPayloads) = scrubPassthrough s0.policy.bufferSize s0.passthrough bs0
        (carry1, pieces) = scrubHost s0.policy s0.hostCarry depassed
    modifyIORef' e.state $ \s -> s
        { passthrough = pass1
        , hostCarry = carry1
        , output = []
        , events = []
        }
    -- Split each passthrough payload into the host queries hat answers and the
    -- leftover it surfaces as UnhandledPassthrough for the server to forward or
    -- log.
    let parts = map partitionPassthrough passPayloads
        unhandled = [UnhandledPassthrough r | (_, r) <- parts, not (B.null r)]
    passEvs <- concat <$> mapM (applySignal e) (concatMap fst parts)
    interleaved <- withForeignPtr e.term $ \t -> do
        evs <- concat <$> mapM (feedPiece e t) pieces
        reconcileHistory e t
        pure evs
    s1 <- readIORef e.state
    pure $ passEvs
        <> unhandled
        <> interleaved
        <> reverse s1.events
        <> [ScreenChanged | not (null pieces)]

-- | Set the options-driven policy 'feed' scrubs under (see 'HostPolicy').
setHostPolicy :: Emulator -> HostPolicy -> IO ()
setHostPolicy e pol = modifyIORef' e.state $ \s -> s { policy = pol }

-- | Set the pane title (from @select-pane -T@, a restore, or a title the
-- server accepted from the app); whether it changed.
setTitle :: Emulator -> Text -> IO Bool
setTitle e t = atomicModifyIORef' e.state $ \s ->
    (s { title = t }, t /= s.title)

-- | tmux's @screen_push_title@: push the title, the stack keeping the
-- latest ten.
pushTitle :: Emulator -> IO ()
pushTitle e = modifyIORef' e.state $ \s -> s { titles = take 10 (s.title : s.titles) }

-- | tmux's @screen_pop_title@: the title from the top of the stack, if any,
-- becomes the title; the title after.
popTitle :: Emulator -> IO Text
popTitle e = atomicModifyIORef' e.state $ \s -> case s.titles of
    t : rest -> (s { title = t, titles = rest }, t)
    [] -> (s, s.title)

-- | The title stack, top first.
titleStack :: Emulator -> IO [Text]
titleStack e = (.titles) <$> readIORef e.state

-- | Replace the title stack (a restore).
setTitleStack :: Emulator -> [Text] -> IO ()
setTitleStack e ts = modifyIORef' e.state $ \s -> s { titles = take 10 ts }

-- | Act on one piece of scrubbed output, in stream order.
feedPiece :: Emulator -> Ptr CTerm -> HostPiece -> IO [Event]
feedPiece e t = \case
    HostBytes bs -> feedSegments e t (normaliseColourSets bs)
    HostSignal sig -> case sig of
        HostTitle raw -> pure [TitleRequest raw]
        HostRename raw -> pure [RenameRequest raw]
        HostClipboard raw term -> pure [ClipboardRequest raw term]
        HostKeyMode n -> [] <$ modifyIORef' e.state (\s -> s { keyRequest = n })
        HostErase n raw -> do
            pol <- (.policy) <$> readIORef e.state
            when pol.scrollOnClear (scrollScreenIntoHistory t n)
            feedSegments e t raw
        HostTitleStack ops raw -> do
            evs <- feedSegments e t raw
            pure (evs <> map (\case PushTitle -> TitlePush; PopTitle -> TitlePop) ops)
        HostCursor change raw -> do
            -- RIS resets every mode, the ?2031 subscription with them.
            modifyIORef' e.state $ \s -> s
                { cursorModel = applyCursorChange change s.cursorModel
                , colorSub = s.colorSub && change /= TerminalReset }
            feedSegments e t raw
        HostQuery q -> case q of
            CursorColourQuery term -> pure [OscCursorColourQuery term]
            _ -> do
                reply <- queryReply e t q
                pure [Output reply]

-- | What tmux answers a query about the terminal with, from the pane's
-- state at this point in its output.
queryReply :: Emulator -> Ptr CTerm -> HostQuery -> IO ByteString
queryReply e t q = do
    s <- readIORef e.state
    let mode m ansi = report . (/= 0) <$> c_mode t m (if ansi then 1 else 0)
        report on = if on then 1 else 2
    case q of
        ModeQuery AnsiMode m -> modeReply AnsiMode m <$> case m of
            4 -> mode 4 True
            _ -> pure 0
        ModeQuery DecMode m -> modeReply DecMode m <$> case m of
            3 -> pure 4
            12 -> pure (cursorBlinkReport s.policy.cursorStyle s.cursorModel)
            2031 -> pure (report s.colorSub)
            _ | m `elem` [47, 1047, 1049] ->
                  report . (== screenAlternate) <$> c_get t dataActiveScreen
              | m `elem` reportedDecModes -> mode (fromIntegral m) False
              | otherwise -> pure 0
        StatusQuery pt -> pure (statusReply s.policy.cursorStyle s.cursorModel pt)
        _ -> pure (attributesReply q)
  where
    -- The DEC modes tmux reports straight from the terminal's state.
    reportedDecModes = [1, 6, 7, 25, 1000, 1002, 1003, 1004, 1005, 1006, 2004, 2026]

-- | tmux's @scroll-on-clear@: before an ED 2, or an ED 0 with the cursor
-- home, the primary screen's used lines scroll into the history (tmux's
-- @grid_view_clear_history@), with the cursor kept where it was.
scrollScreenIntoHistory :: Ptr CTerm -> Int -> IO ()
scrollScreenIntoHistory t n = do
    alt <- c_get t dataActiveScreen
    cx <- c_get t dataCursorX
    cy <- c_get t dataCursorY
    rows <- fromIntegral <$> c_get t dataRows
    let wholeScreen = n == 2 || (cx == 0 && cy == 0)
    when (alt /= screenAlternate && wholeScreen) $ do
        (_, painted) <- screenPaintedT t
        let used = length (dropWhileEnd B.null painted)
        unless (used == 0) $ do
            let moves = BL.toStrict $ BB.toLazyByteString $
                    moveTo rows <> mconcat (replicate used (BB.char8 '\n'))
                    <> BB.byteString "\ESC[" <> BB.intDec (fromIntegral cy + 1)
                    <> BB.char8 ';' <> BB.intDec (fromIntegral cx + 1) <> BB.char8 'H'
            BU.unsafeUseAsCStringLen moves $ \(p, len) ->
                c_write t (castPtr p) (fromIntegral len)
  where
    moveTo r = BB.byteString "\ESC[" <> BB.intDec r <> BB.byteString ";1H"
-- | Feed a chunk to libghostty piecewise, splitting at each color query hat
-- answers itself so the query's event lands in stream order among the bytes
-- around it.
feedSegments :: Emulator -> Ptr CTerm -> ByteString -> IO [Event]
feedSegments e t = go
  where
    go bs = case nextQuery bs of
        Nothing -> writeSeg bs
        Just (before, sig, rest) -> do
            outEvs <- writeSeg before
            sigEvs <- applySignal e sig
            ((outEvs <> sigEvs) <>) <$> go rest
    -- After feeding a segment, collect what libghostty wrote back to the pty
    -- (a DA/CPR reply), less what tmux leaves unanswered.
    writeSeg seg
        | B.null seg = pure []
        | otherwise = do
            noteColourBytes e seg
            BU.unsafeUseAsCStringLen seg $ \(p, n) ->
                c_write t (castPtr p) (fromIntegral n)
            s <- readIORef e.state
            writeIORef e.state (s { output = [] })
            let outs = dropDecxcprReply (B.concat (reverse s.output))
            pure [Output outs | not (B.null outs)]

-- | The emulator's replies without its DEC-private cursor reports (DECXCPR,
-- @CSI ? … R@): tmux leaves @CSI ? 6 n@ unanswered, and a reply that lands
-- after the asking app has exited spills into the shell as visible garbage.
-- Plain CPR (@CSI … R@) and every other reply pass through.
dropDecxcprReply :: ByteString -> ByteString
dropDecxcprReply bs =
    case B.breakSubstring "\ESC[?" bs of
        (before, rest)
            | B.null rest -> bs
            | otherwise ->
                let afterIntro = B.drop 3 rest
                    (_params, tailB) = B.span isParam afterIntro
                in case B.uncons tailB of
                    Just (0x52, more) -> before <> dropDecxcprReply more
                    _ -> before <> "\ESC[?" <> dropDecxcprReply afterIntro
  where
    isParam b = (b >= 0x30 && b <= 0x39) || b == 0x3b

-- | Turn a host query hat answers itself into its 'Event', recording the DEC
-- 2031 subscription a @CSI ? 2031 h@\/@l@ toggles (never fed to libghostty, so
-- hat is its sole tracker). The same answer serves an inline query and one
-- wrapped in tmux passthrough.
applySignal :: Emulator -> QuerySignal -> IO [Event]
applySignal e sig = case sig of
    SigColor CsEnable  -> [ColorSchemeQuery]
        <$ modifyIORef' e.state (\s -> s { colorSub = True })
    SigColor CsDisable -> []
        <$ modifyIORef' e.state (\s -> s { colorSub = False })
    SigColor CsQuery   -> pure [ColorSchemeQuery]
    SigOsc target term -> pure [OscColorQuery target term]
    SigPalette n term  -> pure [OscPaletteQuery n term]
    SigNotify raw      -> pure [DesktopNotification raw]

-- | Resize the terminal; libghostty reflows the primary screen itself. The
-- logical lines tmux had trimmed from the history before stay out of it
-- after, and every row the reflow made of the rest is history.
resize :: Emulator -> Size -> IO ()
resize e sz = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> resizeT e t sz

-- | 'resize', carrying each absolute position (row 0 the oldest history row,
-- then the screen's) to where its cell lands, or to the top-left corner when
-- the resize drops it or leaves it out of the history.
resizeTracking :: Emulator -> Size -> [(Int, Int)] -> IO [(Int, Int)]
resizeTracking e sz ps = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    (phys0, size0) <- historyRowsT e t
    let pointOf (r, c)
            | r < size0 = (tagHistory, phys0 - size0 + r, c)
            | otherwise = (tagActive, r - size0, c)
        track (tag, y, x) = c_track t tag (fromIntegral (max 0 x)) (fromIntegral (max 0 y))
    bracket (mapM (track . pointOf) ps) (mapM_ c_untrack) $ \refs -> do
        resizeT e t sz
        (phys1, size1) <- historyRowsT e t
        forM refs $ \ref -> alloca $ \xp -> alloca $ \yp -> do
            ok <- c_tracked_at ref xp yp
            x <- fromIntegral <$> peek xp
            y <- subtract (phys1 - size1) . fromIntegral <$> peek yp
            pure $ if ok == 0 || y < 0 then (0, 0) else (y, x)

-- | 'resize' with the lock already held.
resizeT :: Emulator -> Ptr CTerm -> Size -> IO ()
resizeT e t sz = do
    alt <- c_get t dataActiveScreen
    cols0 <- fromIntegral <$> c_get t dataCols
    let cols1 = max 1 sz.cols
        reflows = cols0 /= cols1
        apply = c_resize t (fromIntegral cols1) (fromIntegral (max 1 sz.rows))
    if alt == screenAlternate
        then do
            apply
            modifyIORef' e.history (\h -> h { primary = ResizedUnseen })
        else do
            (phys0, size0) <- historyRowsT e t
            let hidden0 = phys0 - size0
            trimmed <- if reflows && hidden0 > 0
                then linesBegun <$> mapM (historyRowWrapped t) [0 .. hidden0 - 1]
                else pure 0
            apply
            phys1 <- physicalScrollback t
            hidden1 <- if reflows
                then rowsHolding trimmed phys1 (historyRowWrapped t)
                else pure (min hidden0 phys1)
            modifyIORef' e.history $ \h ->
                h { size = phys1 - hidden1, seen = phys1, primary = RowsSeen }

-- | Take an immutable 'Screen' by reading the live grid straight from
-- libghostty: its cols\/rows, cursor, and every active-area cell.
snapshot :: Emulator -> IO Screen
snapshot e = fst <$> snapshotWithGens e

-- | 'snapshot' plus one generation stamp per row. A row's stamp changes
-- whenever its content may have since the previous snapshot, and never
-- otherwise: two snapshots agreeing on a row's stamp — of this emulator or
-- any other — guarantee they agree on its cells, so a consumer may skip
-- the row.
snapshotWithGens :: Emulator -> IO (Screen, V.Vector Int)
snapshotWithGens e = withMVar e.lock $ \_ ->
    withForeignPtr e.term (readGrid e.cellIntern e.render e.gridCache e.snapBuf)

readGrid
    :: CellIntern -> Ptr CRender -> IORef GridCache -> IORef SnapBuf
    -> Ptr CTerm -> IO (Screen, V.Vector Int)
readGrid ci rp cacheRef bufRef t = do
    cols <- fromIntegral <$> c_get t dataCols
    rows <- fromIntegral <$> c_get t dataRows
    cx   <- fromIntegral <$> c_get t dataCursorX
    cy   <- fromIntegral <$> c_get t dataCursorY
    vis  <- c_get t dataCursorVisible
    (grid, gens) <- readActiveGrid ci rp cacheRef bufRef t rows cols
    pure ( Screen
             { size = Size { rows = fromIntegral rows, cols = fromIntegral cols }
             , cells = grid
             , cursor = Pos { row = cy, col = cx }
             , cursorVisible = vis /= 0
             }
         , gens )

-- | The active viewport's cells, in one render-state pass rather than a
-- grid_ref lookup per cell. Rows the render state reports unchanged since the
-- last snapshot are reused from the cache verbatim — the same 'Cell' vectors,
-- so an unchanged row costs no per-cell marshalling and stays pointer-equal
-- for a downstream frame diff — and the shim skips copying their cells out at
-- all. A dimension change forces every row (the cache no longer fits),
-- matching the render state's full-dirty resize. An all-clean snapshot
-- returns the cached grid as-is.
readActiveGrid
    :: CellIntern -> Ptr CRender -> IORef GridCache -> IORef SnapBuf
    -> Ptr CTerm -> Int -> Int -> IO (V.Vector (V.Vector Cell), V.Vector Int)
readActiveGrid ci rp cacheRef bufRef t rows cols =
    withSnapBuf bufRef rows cols $ \out dirty -> do
        cache <- readIORef cacheRef
        -- The cache serves clean rows only at matching dimensions; every row
        -- in it was built at one snapshot's width, so checking the first
        -- covers them all.
        let fits = V.length cache.rows == rows
                && (rows == 0 || V.length (V.head cache.rows) == cols)
        _ <- c_render_snapshot rp t (fromIntegral cols) (fromIntegral rows)
                out dirty (if fits then 0 else 1)
        let anyDirty y
                | y >= rows = pure False
                | otherwise = do
                    d <- peekElemOff dirty y :: IO Word8
                    if d /= 0 then pure True else anyDirty (y + 1)
        rebuild <- if fits then anyDirty 0 else pure True
        if not rebuild
            then pure (cache.rows, cache.gens)
            else do
                gen <- atomicModifyIORef' generations (\g -> (g + 1, g))
                tagged <- V.generateM rows $ \y -> do
                    clean <- (== 0) <$> (peekElemOff dirty y :: IO Word8)
                    if fits && clean
                        then pure (cache.rows V.! y, cache.gens V.! y)
                        else do
                            -- Within a re-read row, a cell equal to its
                            -- predecessor keeps the predecessor object:
                            -- no intern lookup, and it stays pointer-equal
                            -- for downstream diffs.
                            let mold = if fits then cache.rows V.!? y
                                              else Nothing
                            row <- V.generateM cols $ \x -> do
                                let cellp = out `plusPtr`
                                        ((y * cols + x) * shimCellSize)
                                fresh <- peekShimCell pure
                                    (graphemeMarks t tagActive x y) cellp
                                case mold >>= (V.!? x) of
                                    Just oldc | oldc == fresh -> pure oldc
                                    _ -> shareVals ci fresh
                            pure (row, gen)
                let (grid, gens) = V.unzip tagged
                writeIORef cacheRef GridCache { rows = grid, gens }
                pure (grid, gens)

-- | Hand the shim's cell array (@rows*cols@ cells) and per-row dirty flags
-- from the reusable staging buffer, growing it if the grid outgrew it. Only
-- valid under the emulator lock, like every snapshot read.
withSnapBuf :: IORef SnapBuf -> Int -> Int -> (Ptr () -> Ptr Word8 -> IO a) -> IO a
withSnapBuf ref rows cols k = do
    let cells = rows * cols * shimCellSize
    sb <- readIORef ref
    sb' <- if sb.cap >= cells + rows then pure sb else do
        fp <- mallocForeignPtrBytes (cells + rows)
        let grown = SnapBuf { buf = fp, cap = cells + rows }
        writeIORef ref grown
        pure grown
    withForeignPtr sb'.buf $ \p -> k (castPtr p) (p `plusPtr` cells)

-- | Read one row's @cols@ cells under a point tag (active or history) into a
-- vector of 'Cell's: one bulk crossing fills the whole row, resolving the
-- page once instead of per cell. @share@ interns each cell ('shareVals' for
-- rows that are retained) or passes it through ('pure' for rows read once
-- and dropped, where interning would only pay Map lookups).
readRow :: (Cell -> IO Cell) -> Ptr CTerm -> CInt -> Int -> Int -> IO (V.Vector Cell)
readRow share t tag y cols =
    allocaBytes (max 1 cols * shimCellSize) $ \out -> do
        _ <- c_row_cells t tag (fromIntegral y) (fromIntegral cols) out
        V.generateM cols $ \c ->
            let cellp = out `plusPtr` (c * shimCellSize)
            in peekShimCell share (graphemeMarks t tag c y) cellp

-- | The combining codepoints of a cluster cell: the full cluster minus its
-- base. Retries once with the exact size if a cluster outgrows the buffer.
graphemeMarks :: Ptr CTerm -> CInt -> Int -> Int -> IO [Char]
graphemeMarks t tag x y = go 16
  where
    go cap = allocaArray cap $ \buf -> alloca $ \lenp -> do
        r <- c_graphemes t tag (fromIntegral x) (fromIntegral y)
                buf (fromIntegral cap) lenp
        n <- fromIntegral <$> peek lenp
        case () of
            _ | r == resSuccess ->
                    map (chr . fromIntegral) . drop 1 <$> peekArray n buf
              | r == resOutOfSpace, n > cap -> go n
              | otherwise -> pure []

-- | Marshal one 'GhostShimCell' the shim just filled into a 'Cell': a
-- zero-width continuation renders as empty, a zero codepoint as a space, and
-- the flag bitmask and tagged colors decode as in the shim's header. @share@
-- interns the fresh cell so equal cells across the grid and scrollback
-- collapse to one shared heap object — or skips that for a transient read.
peekShimCell :: (Cell -> IO Cell) -> IO [Char] -> Ptr () -> IO Cell
peekShimCell share fetchMarks p = do
    cp    <- peekCellCodepoint p
    g     <- peekCellGrapheme p
    w     <- peekCellWidth p
    sty   <- peekShimStyle p
    mks <- if g /= 0 && w /= 0 then fetchMarks else pure []
    let ch | cp == 0   = ' '
           | otherwise = chr (fromIntegral cp)
        ct = case fromIntegral w :: Int of
            0 -> Continuation
            n -> Glyph ch mks (if n >= 2 then Wide else Narrow)
    share $! Cell { content = ct, style = sty }

-- | The style half of a shim cell: the flag bitmask and tagged colors decode
-- as in the shim's header.
peekShimStyle :: Ptr () -> IO Style
peekShimStyle p = do
    flags <- peekCellFlags p
    fgT   <- peekCellFgTag p
    fgV   <- peekCellFgVal p
    bgT   <- peekCellBgTag p
    bgV   <- peekCellBgVal p
    let has m = flags .&. m /= 0
    pure Style
        { fg = color fgT fgV
        , bg = color bgT bgV
        , bold = has 1
        , underline = has 2
        , italic = has 4
        , reverse = has 8
        , strike = has 16
        , blink = has 32
        , faint = has 64
        }
  where
    color :: CInt -> Word32 -> Color
    color tag val
        | tag == 1  = Indexed (fromIntegral val)
        | tag == 2  = RGB (chan 16) (chan 8) (chan 0)
        | otherwise = DefaultColor
      where chan s = fromIntegral ((val `shiftR` s) .&. 0xff)

-- | The mode flags apps have toggled. libghostty tracks the alternate screen,
-- focus reporting, and mouse tracking; the color-scheme subscription hat tracks
-- itself (its ?2031 toggle is never fed to the terminal).
modes :: Emulator -> IO Modes
modes e = withMVar e.lock $ \_ -> do
    cr <- (.colorSub) <$> readIORef e.state
    withForeignPtr e.term $ \t -> do
        alt   <- c_get t dataActiveScreen
        foc   <- c_mode t 1004 0
        m1000 <- c_mode t 1000 0
        m1002 <- c_mode t 1002 0
        m1003 <- c_mode t 1003 0
        let mouse | m1003 /= 0 = MouseMove
                  | m1002 /= 0 = MouseDrag
                  | m1000 /= 0 = MouseClick
                  | otherwise  = MouseOff
        pure Modes
            { altScreen = alt == screenAlternate
            , mouse = mouse
            , focusReport = foc /= 0
            , colorReport = cr
            }

vtModes :: Emulator -> IO VtModes
vtModes e = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    let dec m = (/= 0) <$> c_mode t m 0
    VtModes <$> dec 25 <*> ((/= 0) <$> c_mode t 4 1) <*> dec 1 <*> dec 66
        <*> dec 6 <*> dec 7 <*> dec 2004 <*> dec 2026

-- | The mouse encodings the app turned on: SGR (?1006) and UTF-8 (?1005).
mouseEncoding :: Emulator -> IO (Bool, Bool)
mouseEncoding e = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    s <- c_mode t 1006 0
    u <- c_mode t 1005 0
    pure (s /= 0, u /= 0)

-- | Which of 'carriedDecModes' the app has set.
decModes :: Emulator -> IO [Int]
decModes e = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t ->
    filterM (\m -> (/= 0) <$> c_mode t (fromIntegral m) 0) carriedDecModes

-- | Whether the app put the keypad in application mode (DECKPAM, @ESC =@).
keypadMode :: Emulator -> IO Bool
keypadMode e = withMVar e.lock $ \_ ->
    withForeignPtr e.term $ \t -> (/= 0) <$> c_mode t 66 0

-- | Whether the alternate screen is the active one.
onAlternateScreen :: Emulator -> IO Bool
onAlternateScreen e = withMVar e.lock $ \_ ->
    withForeignPtr e.term $ \t -> (== screenAlternate) <$> c_get t dataActiveScreen

-- | The cursor colour the program set (OSC 12), if it set one.
appCursorColour :: Emulator -> IO (Maybe Rgb)
appCursorColour e = withMVar e.lock $ \_ -> do
    c <- readIORef e.colours
    case c.cursorColour of
        Just v -> pure v
        Nothing -> do
            v <- withForeignPtr e.term $ \t -> getRgb t dataColorCursor
            modifyIORef' e.colours (\m -> m { cursorColour = Just v })
            pure v

-- | The default foreground and background the program set (OSC 10, 11),
-- where it set them.
appDefaultColours :: Emulator -> IO (Maybe Rgb, Maybe Rgb)
appDefaultColours e = withMVar e.lock $ \_ -> do
    c <- readIORef e.colours
    case c.defaults of
        Just v -> pure v
        Nothing -> do
            v <- withForeignPtr e.term $ \t ->
                (,) <$> getRgb t dataColorForeground <*> getRgb t dataColorBackground
            modifyIORef' e.colours (\m -> m { defaults = Just v })
            pure v

getRgb :: Ptr CTerm -> CInt -> IO (Maybe Rgb)
getRgb t sel = allocaBytes 3 $ \p -> do
    r <- c_get_into t sel (castPtr p)
    if r /= resSuccess then pure Nothing else Just <$> rgbAt p 0

-- | The palette entries the program changed (OSC 4), by index.
paletteOverrides :: Emulator -> IO (Map Int Rgb)
paletteOverrides e = withMVar e.lock $ \_ -> do
    c <- readIORef e.colours
    case c.overrides of
        Just v -> pure v
        Nothing -> do
            v <- withForeignPtr e.term readOverrides
            modifyIORef' e.colours (\m -> m { overrides = Just v })
            pure v
  where
    readOverrides t = allocaBytes 768 $ \eff -> allocaBytes 768 $ \dflt -> do
        r1 <- c_get_into t dataColorPalette (castPtr eff)
        r2 <- c_get_into t dataColorPaletteDefault (castPtr dflt)
        effBytes <- BU.unsafePackCStringLen (castPtr eff, 768)
        dfltBytes <- BU.unsafePackCStringLen (castPtr dflt, 768)
        if r1 /= resSuccess || r2 /= resSuccess || effBytes == dfltBytes
            then pure Map.empty else do
            pairs <- mapM (\i -> (,,) i <$> rgbAt eff i <*> rgbAt dflt i) [0 .. 255]
            pure (Map.fromList [ (i, c) | (i, c, d) <- pairs, c /= d ])

-- | Lay @entries@ over the terminal's built-in palette as its defaults:
-- what OSC 4 queries answer and an OSC 104 reset returns to. Programs'
-- own OSC 4 changes survive it.
setPaletteDefaults :: Emulator -> Map Int Rgb -> IO ()
setPaletteDefaults e entries = withMVar e.lock $ \_ -> do
    pd <- readIORef e.palette
    unless (pd.applied == entries) $ withForeignPtr e.term $ \t -> do
        base <- case pd.builtin of
            Just b -> pure b
            Nothing -> allocaBytes 768 $ \p -> do
                _ <- c_get_into t dataColorPaletteDefault (castPtr p)
                B.packCStringLen (castPtr p, 768)
        let bytes = B.pack (concat
                [ maybe (B.unpack (B.take 3 (B.drop (3 * i) base))) (\(r, g, b) -> [r, g, b])
                    (Map.lookup i entries)
                | i <- [0 .. 255] ])
        BU.unsafeUseAsCString bytes $ \p -> () <$ c_set t optColorPalette (castPtr p)
        writeIORef e.palette PaletteDefaults { builtin = Just base, applied = entries }
        modifyIORef' e.colours (\m -> m { overrides = Nothing })

rgbAt :: Ptr Word8 -> Int -> IO Rgb
rgbAt p i = (,,) <$> peekByteOff p (3 * i) <*> peekByteOff p (3 * i + 1)
    <*> peekByteOff p (3 * i + 2)

-- | Whether the app enabled bracketed paste (?2004).
bracketedPaste :: Emulator -> IO Bool
bracketedPaste e = withMVar e.lock $ \_ ->
    withForeignPtr e.term $ \t -> (/= 0) <$> c_mode t 2004 0

-- | Encode a cursor key per the terminal's DECCKM state: application cursor
-- keys get @ESC O _@, normal mode @ESC [ _@.
encodeKey :: Emulator -> CursorKey -> IO ByteString
encodeKey e key = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    app <- c_mode t 1 0
    let intro = if app /= 0 then "\ESCO" else "\ESC["
        final = case key of
            CursorUp    -> "A"
            CursorDown  -> "B"
            CursorRight -> "C"
            CursorLeft  -> "D"
            CursorHome  -> "H"
            CursorEnd   -> "F"
    pure (intro <> final)

-- | Encode a modified key press in the kitty CSI-u form once the pane's app
-- pushed kitty flags. 'Nothing' when it has not or the encoder cannot spell
-- the key: the caller encodes it as the extended-key mode says.
encodeKeyPress :: Emulator -> KeyPress -> IO (Maybe ByteString)
encodeKeyPress e kp = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    kf <- readKittyFlags t
    if kf /= 0
        then allocaBytes cap $ \buf -> do
            n <- c_encode_key t (fromIntegral kp.code) (fromIntegral kp.mods)
                    buf (fromIntegral cap)
            if n < 0
                then pure Nothing
                else Just <$> B.packCStringLen (castPtr buf, fromIntegral n)
        else pure Nothing
  where
    cap = 64 :: Int

-- | The key protocols the pane's app has turned on: the extended-key mode
-- hat tracks itself (its @CSI > 4@ requests never reach libghostty) and the
-- kitty flags libghostty tracks.
keyModes :: Emulator -> IO KeyModes
keyModes e = withMVar e.lock $ \_ -> do
    ext <- (.keyRequest) <$> readIORef e.state
    kf <- withForeignPtr e.term readKittyFlags
    pure KeyModes { extendedKeys = ext, kittyFlags = kf }

readKittyFlags :: Ptr CTerm -> IO Int
readKittyFlags t = alloca $ \kfp -> do
    poke kfp 0
    _ <- c_key_modes t kfp
    fromIntegral <$> (peek kfp :: IO Word8)

-- | The current window title: an OSC 0\/2 title polled from libghostty, or a
-- screen\/tmux ESC k title scrubbed from the stream.
title :: Emulator -> IO Text
title e = (.title) <$> readIORef e.state

-- | The emulator's live pen: the style the next glyph would take. libghostty
-- surfaces it only through the shim's formatter round-trip.
currentPen :: Emulator -> IO Style
currentPen e = withMVar e.lock $ \_ -> withForeignPtr e.term (currentPenT e)

-- | 'currentPen' with the lock already held.
currentPenT :: Emulator -> Ptr CTerm -> IO Style
currentPenT e t =
    allocaBytes shimCellSize $ \cellp -> do
        _ <- c_pen t cellp
        (.style) <$> peekShimCell (shareVals e.cellIntern) (pure []) cellp

-- Scrollback lives inside libghostty (the HISTORY point tag), which retains
-- rows by a byte budget; the history hat exposes is the newest of them, as
-- many as tmux's grid would hold ('History'). 'scrollbackLine' 0 is its
-- oldest row.

-- | How many scrollback rows hat exposes: tmux's @history_size@.
scrollbackLength :: Emulator -> IO Int
scrollbackLength e = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t ->
    snd <$> historyRowsT e t

-- | libghostty's scrollback row count, and how many of its newest rows are
-- the history.
historyRowsT :: Emulator -> Ptr CTerm -> IO (Int, Int)
historyRowsT e t = do
    phys <- physicalScrollback t
    h <- readIORef e.history
    pure (phys, exposedRows h phys)

-- | Bring the history up to date with what output did to libghostty's
-- primary scrollback. The alternate screen's scrollback is not the
-- history, and the primary's is unreadable while it is active.
reconcileHistory :: Emulator -> Ptr CTerm -> IO ()
reconcileHistory e t = do
    alt <- c_get t dataActiveScreen
    unless (alt == screenAlternate) $ do
        phys <- physicalScrollback t
        modifyIORef' e.history (afterOutput phys)

-- | Take every row libghostty's scrollback now holds as the history.
holdAllHistory :: Emulator -> Ptr CTerm -> IO ()
holdAllHistory e t = do
    phys <- physicalScrollback t
    modifyIORef' e.history $ \h -> h { size = phys, seen = phys, primary = RowsSeen }

-- | Whether a scrollback row soft-wraps, by libghostty's index.
historyRowWrapped :: Ptr CTerm -> Int -> IO Bool
historyRowWrapped t y = (/= 0) <$> c_row_wrapped t tagHistory (fromIntegral y)

-- | Scrollback line by age within the exposed window: 0 is the oldest.
scrollbackLine :: Emulator -> Int -> IO (Maybe (V.Vector Cell))
scrollbackLine e i = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    (phys, exposed) <- historyRowsT e t
    if i < 0 || i >= exposed
        then pure Nothing
        else do
            cols <- fromIntegral <$> c_get t dataCols
            Just <$> readRow (shareVals e.cellIntern) t tagHistory (phys - exposed + i) cols

-- | The live grid painted to its replay bytes ('paintShimRow' per row, top
-- first) with its size, under one lock hold — the capture path's grid read,
-- which never marshals a 'Cell'. See 'Hat.Server.captureReloadScreen'.
screenPainted :: Emulator -> IO (Size, [ByteString])
screenPainted e = withMVar e.lock $ \_ -> withForeignPtr e.term screenPaintedT

-- | 'screenPainted' with the lock already held.
screenPaintedT :: Ptr CTerm -> IO (Size, [ByteString])
screenPaintedT t = do
    rows <- fromIntegral <$> c_get t dataRows
    cols <- fromIntegral <$> c_get t dataCols
    let cap = max 1 cols * 68 + 64
    painted <- allocaBytes cap $ \out ->
        mapM (\r -> paintShimRow t tagActive r cols out cap) [0 .. rows - 1]
    pure ( Size { rows = fromIntegral rows, cols = fromIntegral cols }
         , painted )

-- | The cursor style the program set, as tmux reports it.
appCursor :: Emulator -> IO CursorModel
appCursor e = (.cursorModel) <$> readIORef e.state

-- | The cursor's position, and whether it is visible.
cursorState :: Emulator -> IO (Pos, Bool)
cursorState e = withMVar e.lock $ \_ -> withForeignPtr e.term cursorStateT

-- | 'cursorState' with the lock already held.
cursorStateT :: Ptr CTerm -> IO (Pos, Bool)
cursorStateT t = do
    cx  <- fromIntegral <$> c_get t dataCursorX
    cy  <- fromIntegral <$> c_get t dataCursorY
    vis <- c_get t dataCursorVisible
    pure (Pos { row = cy, col = cx }, vis /= 0)

-- | Whether the next glyph wraps to a new line before printing: the cursor
-- printed into the last column with autowrap (DECAWM) on. libghostty holds
-- the cursor on that column with a flag where tmux steps it one past.
cursorPendingWrap :: Emulator -> IO Bool
cursorPendingWrap e = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    pending <- c_get t dataCursorPendingWrap
    awm <- c_mode t 7 0
    pure (pending > 0 && awm /= 0)

-- | The whole grid, exposed history then screen, as libghostty records each
-- cell ('Raw.RawGrid'), read under one lock hold.
rawGrid :: Emulator -> IO Raw.RawGrid
rawGrid e = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    (phys, exposed) <- historyRowsT e t
    lim <- (.limit) <$> readIORef e.history
    cols <- fromIntegral <$> c_get t dataCols
    rows <- fromIntegral <$> c_get t dataRows
    let coords = [ (tagHistory, y) | y <- [phys - exposed .. phys - 1] ]
              <> [ (tagActive, y)  | y <- [0 .. rows - 1] ]
    ls <- allocaBytes (max 1 cols * rawCellSize) $ \out ->
        mapM (\(tag, y) -> rawLine t tag y cols out) coords
    pure Raw.RawGrid
        { cols = cols, rows = rows, hsize = exposed, hlimit = max 0 lim
        , lines = ls }

rawLine :: Ptr CTerm -> CInt -> Int -> Int -> Ptr () -> IO Raw.RawLine
rawLine t tag y cols out = do
    _ <- c_raw_row t tag (fromIntegral y) (fromIntegral cols) out
    w <- c_row_wrapped t tag (fromIntegral y)
    sp <- c_row_prompt t tag (fromIntegral y)
    cs <- mapM (\x -> rawCell t tag x y (out `plusPtr` (x * rawCellSize)))
        [0 .. cols - 1]
    pure Raw.RawLine { wrapped = w /= 0, prompt = sp == 1, cells = cs }

-- | Decode one 'GhostShimRawCell' per the shim header's field encoding.
rawCell :: Ptr CTerm -> CInt -> Int -> Int -> Ptr () -> IO Raw.RawCell
rawCell t tag x y p = do
    f <- peekRawCell p
    let width = case f.rfWide of
            1 -> Raw.RawWide
            2 -> Raw.SpacerTail
            3 -> Raw.SpacerHead
            _ -> Raw.RawNarrow
        isGlyph = f.rfContent <= 1 && f.rfCodepoint /= 0
    marks <- if isGlyph && f.rfContent == 1
        then graphemeMarks t tag x y
        else pure []
    link <- if f.rfHasLink /= 0 then cellLink t tag x y else pure Nothing
    let has m = f.rfAttrs .&. m /= 0
        ul = case f.rfUnderline of
            n | n >= 1 && n <= 5 -> toEnum (fromIntegral n)
            _ -> Raw.NoUnderline
    pure Raw.RawCell
        { text = if isGlyph then chr (fromIntegral f.rfCodepoint) : marks else []
        , width = width
        , bgOnly = f.rfContent >= 2
        , attrs = Raw.RawAttrs
            { bold = has 1, faint = has 2, italic = has 4, blink = has 8
            , inverse = has 16, invisible = has 32, strike = has 64
            , overline = has 128, underline = ul }
        , fg = rawColor f.rfFgTag f.rfFgVal
        , bg = rawColor f.rfBgTag f.rfBgVal
        , us = rawColor f.rfUsTag f.rfUsVal
        , link = link
        }
  where
    rawColor :: CInt -> Word32 -> Raw.RawColor
    rawColor tg v
        | tg == 1   = Raw.RawPalette (fromIntegral v)
        | tg == 2   = Raw.RawRgb (chan 16) (chan 8) (chan 0)
        | otherwise = Raw.RawDefault
      where chan s = fromIntegral ((v `shiftR` s) .&. 0xff)

-- | The OSC 8 hyperlink on a screen cell, if any.
screenLink :: Emulator -> Int -> Int -> IO (Maybe Text)
screenLink e x y = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t ->
    cellLink t tagActive x y

cellLink :: Ptr CTerm -> CInt -> Int -> Int -> IO (Maybe Text)
cellLink t tag x y = go 256
  where
    go cap = allocaBytes cap $ \buf -> do
        n <- fromIntegral <$>
            c_cell_link t tag (fromIntegral x) (fromIntegral y) buf (fromIntegral cap)
        if | n <= 0 -> pure Nothing
           | n > cap -> go n
           | otherwise -> Just . TE.decodeUtf8Lenient
                <$> B.packCStringLen (castPtr buf, n)

-- | Every exposed scrollback line painted to its replay bytes, oldest first,
-- under one lock hold: one native formatter pass over the history range
-- ('ghost_shim_format_history'), split at its CRLF row separators. Each row
-- stands alone, so a per-line replay under 'seedBytes' reproduces it. Rows
-- the formatter leaves empty — trimmed from the tail, or blank rows whose
-- cells carry only a background — are repainted by 'paintShimRow', which
-- preserves that background. See 'Hat.Server.captureReloadScreen'.
scrollbackPainted :: Emulator -> IO [ByteString]
scrollbackPainted e = withMVar e.lock $ \_ -> withForeignPtr e.term (scrollbackPaintedT e)

-- | 'scrollbackPainted' with the lock already held.
scrollbackPaintedT :: Emulator -> Ptr CTerm -> IO [ByteString]
scrollbackPaintedT e t = do
    (phys, exposed) <- historyRowsT e t
    if exposed <= 0
        then pure []
        else do
            cols <- fromIntegral <$> c_get t dataCols
            blob <- formatHistory t (phys - exposed) (phys - 1) cols
            let rows0 = take exposed (splitCrlf blob ++ repeat B.empty)
            -- 68 covers a markless cell's worst case ('cellSgr' ≤ 54 + 4
            -- UTF-8 bytes); grapheme marks eat the shared slack, overflowing
            -- into a retry.
            let cap = max 1 cols * 68 + 64
            allocaBytes cap $ \out ->
                mapM (\(i, r) -> if B.null r
                        then paintShimRow t tagHistory (phys - exposed + i)
                                cols out cap
                        else pure r)
                    (zip [0 ..] rows0)

-- | The formatter blob for history rows [from, to]; throws when libghostty
-- cannot format the range, which aborts the capture before anything is torn
-- down. See 'scrollbackPainted'.
formatHistory :: Ptr CTerm -> Int -> Int -> Int -> IO ByteString
formatHistory t from to cols = alloca $ \pp -> do
    n <- c_format_history t (fromIntegral from) (fromIntegral to)
            (fromIntegral cols) pp
    if n < 0
        then ioError (userError "scrollback capture: history formatter failed")
        else do
            p <- peek pp
            B.packCStringLen (castPtr p, fromIntegral n)
                `finally` c_format_release p (fromIntegral n)

-- | Split at CRLF row separators; row content never contains CR or LF.
splitCrlf :: ByteString -> [ByteString]
splitCrlf bs = case B.breakSubstring "\r\n" bs of
    (h, rest) | B.null rest -> [h]
              | otherwise   -> h : splitCrlf (B.drop 2 rest)

-- | One row's replay bytes from the C painter ('ghost_shim_paint_row'),
-- retried into a bigger buffer when the row outgrows @out@. Must stay
-- byte-identical to 'paintLineBytes' over the same row's cells (pinned in
-- @EmulatorSpec@).
paintShimRow :: Ptr CTerm -> CInt -> Int -> Int
             -> Ptr Word8 -> Int -> IO ByteString
paintShimRow t tag y cols = attempt
  where
    attempt out cap = do
        n <- c_paint_row t tag (fromIntegral y) (fromIntegral cols)
                out (fromIntegral cap)
        if n >= 0
            then B.packCStringLen (castPtr out, fromIntegral n)
            else allocaBytes (cap * 4) $ \bigger -> attempt bigger (cap * 4)

-- | A scrollback row's text (indexed as 'scrollbackLine') as
-- 'columnsText' reads its cells' base characters.
scrollbackLineText :: Emulator -> Int -> IO Text
scrollbackLineText e i = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    (phys, exposed) <- historyRowsT e t
    if i < 0 || i >= exposed
        then pure T.empty
        else do
            cols <- fromIntegral <$> c_get t dataCols
            allocaArray cols $ \out -> do
                _ <- c_row_chars t tagHistory (fromIntegral (phys - exposed + i))
                        (fromIntegral cols) out
                chars <- VS.generateM cols (peekElemOff out)
                evaluate (columnsText cols (charOf . (chars VS.!)))
  where
    charOf w
        | w == shimSpacer = Nothing
        | w == 0 = Just ' '
        | otherwise = Just (chr (fromIntegral w))

-- | Whether a scrollback row (indexed as 'scrollbackLine') soft-wraps onto
-- the next row.
scrollbackLineWrapped :: Emulator -> Int -> IO Bool
scrollbackLineWrapped e i = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    (phys, exposed) <- historyRowsT e t
    if i < 0 || i >= exposed
        then pure False
        else historyRowWrapped t (phys - exposed + i)

-- | Whether a live-screen row soft-wraps onto the next row.
screenRowWrapped :: Emulator -> Int -> IO Bool
screenRowWrapped e r = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t ->
    if r < 0
        then pure False
        else (/= 0) <$> c_row_wrapped t tagActive (fromIntegral r)

-- | Change @history-limit@ ('afterLimit'). libghostty already bounds the
-- history's memory, so the rows trimmed stay there, hidden.
setScrollbackLimit :: Emulator -> Int -> IO ()
setScrollbackLimit e limit = withMVar e.lock $ \_ ->
    modifyIORef' e.history (afterLimit limit)

-- | Drop all scrollback (the live screen is untouched): libghostty clears its
-- history on ED 3 (@CSI 3 J@).
clearScrollback :: Emulator -> IO ()
clearScrollback e = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    feedBytes t "\ESC[3J"
    holdAllHistory e t

-- | tmux's @resize-pane -T@: drop the screen lines below the cursor and pull
-- as many of the newest history lines back down on top, so the cursor ends on
-- the bottom row (or as near as the history allows). The alternate screen,
-- which has no history, is left alone. Done under one lock hold — read, clear
-- and repaint — so no program output interleaves.
trimHistoryBelowCursor :: Emulator -> IO ()
trimHistoryBelowCursor e = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    alt <- c_get t dataActiveScreen
    unless (alt == screenAlternate) $ do
        (sz, screen) <- screenPaintedT t
        (cur, vis) <- cursorStateT t
        hist <- scrollbackPaintedT e t
        pen <- currentPenT e t
        let rows = fromIntegral sz.rows
            n = min (length hist) (rows - 1 - cur.row)
            (kept, pulled) = splitAt (length hist - n) hist
            screen' = pulled <> take (rows - n) screen
            plain = Modes
                { altScreen = False, mouse = MouseOff
                , focusReport = False, colorReport = False }
        unless (n <= 0) $ do
            feedBytes t "\ESC[H\ESC[2J\ESC[3J"
            unless (null kept) $ feedBytes t (seedBytes (min (length kept) rows) kept)
            feedBytes t (restorePainted plain pen cur { row = cur.row + n } vis screen')
            holdAllHistory e t

-- | Seed a fresh emulator's history with captured painted lines (oldest
-- first, 'paintLineBytes' each), trimmed to the current limit. libghostty
-- owns scrollback and offers no way to inject history rows directly, so
-- replay them as bytes: each line closed by a reset, then scroll the
-- whole block up out of the viewport with SU (@CSI n S@), which pushes
-- primary-screen rows into history and leaves a blank screen for a following
-- 'restorePainted'. The reload-restore companion to it.
seedScrollback :: Emulator -> [ByteString] -> IO ()
seedScrollback e ls = withMVar e.lock $ \_ -> withForeignPtr e.term $ \t -> do
    lim <- (.limit) <$> readIORef e.history
    let kept = drop (length ls - lim) ls
        n = length kept
    unless (n == 0) $ do
        rows <- fromIntegral <$> c_get t dataRows
        feedBytes t (seedBytes (min n rows) kept)
        holdAllHistory e t

-- | The bytes 'seedScrollback' feeds: an opening reset, then each painted
-- line closed by a reset — the pen is default at every line boundary, so the
-- scrolls between lines and the final SU erase revealed rows under the
-- default background — CRLF-separated (no trailing CRLF, so the last line is
-- not left one row low), then SU by @su@ to scroll every line into history.
seedBytes :: Int -> [ByteString] -> ByteString
seedBytes su ls = BL.toStrict $ BB.toLazyByteString $
       BB.byteString "\ESC[0m"
    <> mconcat (intersperse (BB.byteString "\r\n") (map paintedLine ls))
    <> BB.byteString "\ESC[" <> BB.intDec su <> BB.char8 'S'
  where
    paintedLine bs = BB.byteString bs <> BB.byteString "\ESC[0m"

-- | libghostty's physical scrollback row count (total rows minus the viewport).
physicalScrollback :: Ptr CTerm -> IO Int
physicalScrollback t =
    max 0 . fromIntegral <$> c_get t dataScrollbackRows

feedBytes :: Ptr CTerm -> ByteString -> IO ()
feedBytes t bs = BU.unsafeUseAsCStringLen bs $ \(p, n) ->
    c_write t (castPtr p) (fromIntegral n)
