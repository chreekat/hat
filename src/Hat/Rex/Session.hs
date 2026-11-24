-- | What a client attached to a Rex session knows of it, and what it
-- decides from what the server tells it.
--
-- The view is only ever replaced whole, by a newer one fetched from the
-- server: events say that it changed, never how. Rex sends
-- @session_view_changed@ after every event that changes what the view
-- reports, so the events naming one change (a window made active, a block
-- closed) need no handling of their own.
module Hat.Rex.Session
    ( chooseSession
    , focusedPane
    , endsAttach
      -- * Following a session
    , Session
    , heldView
    , paneTitles
    , Effect (..)
    , Step (..)
    , attached
    , applyEvent
    , applyView
      -- * A pane's stream
    , StreamEnd (..)
    , streamEnd
    ) where

import Data.List (find, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T

import Hat.Rex.Conn (Close (..))
import Hat.Rex.Control
import Hat.Rex.View

-- | The session to attach to: the one whose label or id was asked for, or
-- the first the server lists.
chooseSession :: Maybe Text -> [SessionEntry] -> Either Text SessionEntry
chooseSession wanted sessions = case wanted of
    Nothing -> maybe (Left "the Rex server has no sessions") Right (listToMaybe sessions)
    Just w -> maybe (Left ("can't find session: " <> w)) Right $
        find (\s -> s.label == w) sessions
            `orElse` find (\s -> s.sessionId == SessionId w) sessions
  where
    orElse a b = maybe b Just a

-- | The pane a view shows the user typing into: the focused block of the
-- active window, which must be a terminal.
focusedPane :: View -> Either Text BlockId
focusedPane view = do
    wid <- maybe (Left "the session has no windows") Right view.activeWindow
    win <- maybe (Left "the session's active window is not in its view") Right $
        find (\w -> w.windowId == wid) view.windows
    bid <- maybe (Left "the session's active window has no focused pane") Right win.focusedBlock
    block <- maybe (Left "the focused pane is not in its window's view") Right $
        find (\b -> b.blockId == bid) (concatMap (.blocks) win.layers)
    case block.creatorName of
        Just c | c == terminalCreator -> Right bid
        other -> Left ("the focused pane is not a terminal (its creator is "
            <> maybe "unnamed" id other <> ")")

-- | Whether an event means the session attached to is gone.
endsAttach :: SessionId -> Event -> Bool
endsAttach sid = \case
    SessionDestroyed s -> s == sid
    _ -> False

-- | A session as its client holds it.
data Session = Session
    { sessionId :: SessionId
    , view :: View
    , titles :: Map BlockId Text
    , covered :: Int
        -- ^ the place among the connection's events up to which the view
        -- takes them into account
    , heard :: Int  -- ^ the newest revision an event has told of
    , droppedAt :: Int
        -- ^ the place of the last event about the session that the server
        -- dropped; 0 when it dropped none
    , fetch :: Fetch
    , mirrored :: [BlockId]  -- ^ the panes whose streams are asked for
    }
    deriving (Eq, Show)

-- | Whether the view is being asked for.
data Fetch = Settled | Fetching
    deriving (Eq, Show)

-- | The newest view of the session the client has.
heldView :: Session -> View
heldView s = s.view

-- | The titles the session's terminals have told of.
paneTitles :: Session -> Map BlockId Text
paneTitles s = s.titles

-- | Something for the client to do.
data Effect
    = FetchView             -- ^ ask for the session's view
    | OpenStream BlockId    -- ^ start mirroring a pane's terminal
    | CloseStream BlockId   -- ^ stop mirroring it
    deriving (Eq, Show)

-- | Where a session stands after something the server said.
data Step
    = Step Session [Effect]  -- ^ what to do, in order
    | SessionOver            -- ^ nothing is left to show
    deriving (Eq, Show)

-- | Start following a session from the view its attach gave, with the
-- place among the connection's events its response named. 'Left' says
-- why a session has nothing to show.
attached :: SessionId -> Int -> View -> Either Text (Session, [Effect])
attached sid at view = case (view.activeWindow, activeWindowOf view) of
    (Nothing, _) -> Left "the session has no windows"
    (Just _, Nothing) -> Left "the session's active window is not in its view"
    (Just _, Just _) -> Right (streams Session
        { sessionId = sid, view, titles = Map.empty
        , covered = at, heard = view.revision, droppedAt = 0
        , fetch = Settled, mirrored = [] })

-- | Take an event, with its place among the connection's events. One the
-- view already takes into account changes nothing, and neither does one
-- about another session.
applyEvent :: Int -> Event -> Session -> Step
applyEvent at event s = case event of
    SessionDestroyed sid | sid == s.sessionId -> SessionOver
    SessionEvent sid (TitleChanged bid title) | sid == s.sessionId ->
        Step s { titles = Map.insert bid title s.titles } []
    SessionEvent sid (ViewChanged revision) | sid == s.sessionId, at > s.covered ->
        refetch s { heard = max s.heard revision }
    EventDropped (Just sid) | sid == s.sessionId, at > s.covered ->
        refetch s { droppedAt = max s.droppedAt at }
    _ -> Step s []

-- | Take the view a fetch gave, with the place among the connection's
-- events its response named. A view older than the one held is not taken.
-- A session left with no window to show is over.
applyView :: Int -> View -> Session -> Step
applyView at view s = case activeWindowOf held.view of
    Nothing -> SessionOver
    Just _ ->
        let (s', changes) = streams held
        in case refetch s' of
            Step s'' again -> Step s'' (changes <> again)
            SessionOver -> SessionOver
  where
    newer = view.revision >= s.view.revision
    held = s
        { view = if newer then view else s.view
        , titles = if newer then Map.restrictKeys s.titles (blocksOf view) else s.titles
        , covered = max s.covered at
        , fetch = Settled }
    blocksOf v = Map.keysSet $ Map.fromList
        [ (b.blockId, ()) | w <- v.windows, l <- w.layers, b <- l.blocks ]

-- | Ask for the view when events have told of more than it holds and it
-- is not already being asked for.
refetch :: Session -> Step
refetch s
    | stale && s.fetch == Settled = Step s { fetch = Fetching } [FetchView]
    | otherwise = Step s []
  where
    stale = s.heard > s.view.revision || s.droppedAt > s.covered

-- | Mirror exactly the terminals the active window draws.
streams :: Session -> (Session, [Effect])
streams s =
    ( s { mirrored = wanted }
    , map CloseStream (s.mirrored \\ wanted) <> map OpenStream (wanted \\ s.mirrored) )
  where
    wanted =
        [ b.blockId
        | Just w <- [activeWindowOf s.view], b <- shownBlocks w
        , b.creatorName == Just terminalCreator ]

-- | What the close of a pane's data connection means.
data StreamEnd
    = PaneGone           -- ^ the pane closed, or its stream ended for good
    | StreamStale        -- ^ a new stream of the pane can be asked for
    | StreamBroken Text  -- ^ why the pane cannot be mirrored, for the user
    deriving (Eq, Show)

streamEnd :: Close -> StreamEnd
streamEnd c = case (c.code, c.reason) of
    (4000, _) -> PaneGone
    (1000, _) -> PaneGone
    (1001, "keepalive timeout") -> StreamStale
    (1013, reason) | reason /= "data handshake rejected" -> StreamStale
    (code, reason) -> StreamBroken $ "the pane's stream closed: "
        <> (if T.null reason then "" else reason <> " ")
        <> "(status " <> T.pack (show code) <> ")"
