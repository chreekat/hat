-- | What a client attached to a Rex session knows of it, and what it
-- decides from what the server tells it.
--
-- The view is only ever replaced whole, by a newer one fetched from the
-- server: events say that it changed, never how. Rex sends
-- @session_view_changed@ after every event that changes what the view
-- reports, so the events naming one change (a window made active, a block
-- closed) change nothing of the view held.
module Hat.Rex.Session
    ( chooseSession
      -- * Following a session
    , Session
    , followedSession
    , heldView
    , paneTitles
    , Effect (..)
    , AskNo (..)
    , answerDeadline
    , Step (..)
    , attached
    , applyEvent
    , applyView
    , viewFailed
    , applySessions
    , unanswered
    ) where

import Data.List (find, nub, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)

import Hat.Micros (Micros, inSeconds, seconds)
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

-- | A session as its client holds it.
data Session = Session
    { sessionId :: SessionId
    , view :: View
    , titles :: Map BlockId Text
        -- ^ the last title each terminal has told of, whether or not the
        -- view holds its block: a title can come before the view that
        -- first holds the block, and a block can leave the view and
        -- come back. A block that has closed has none: the server
        -- names no block twice, so it is not heard of again.
    , covered :: Int
        -- ^ the place among the connection's events up to which the view
        -- takes them into account
    , heard :: Int  -- ^ the newest revision an event has told of
    , droppedAt :: Int
        -- ^ the place of the last event about the session that the server
        -- dropped; 0 when it dropped none
    , fetch :: Fetch
    , unfetched :: Maybe Text
        -- ^ why the view could not be fetched, while it is being found
        -- out whether the session is still there
    , mirrored :: [BlockId]  -- ^ the panes whose streams are asked for
    , asked :: AskNo         -- ^ the last thing asked of the server
    }
    deriving (Eq, Show)

-- | Which of the things a session's follower asks of the server one is,
-- counted from 1; 0 before the first.
newtype AskNo = AskNo Int
    deriving (Eq, Ord, Show)

-- | Whether the view is being asked for.
data Fetch = Settled | Fetching
    deriving (Eq, Show)

followedSession :: Session -> SessionId
followedSession s = s.sessionId

-- | The newest view of the session the client has.
heldView :: Session -> View
heldView s = s.view

-- | The titles the terminals in the session's view have told of.
paneTitles :: Session -> Map BlockId Text
paneTitles s = Map.restrictKeys s.titles (viewBlocks s.view)

viewBlocks :: View -> Set.Set BlockId
viewBlocks v = Set.fromList [ b.blockId | w <- v.windows, l <- w.layers, b <- l.blocks ]

-- | Something for the client to do.
data Effect
    = FetchView             -- ^ ask for the session's view
    | ListSessions          -- ^ ask which sessions the server has
    | OpenStream BlockId    -- ^ start mirroring a pane's terminal
    | CloseStream BlockId   -- ^ stop mirroring it
    | ExpectAnswer AskNo Micros
        -- ^ say 'unanswered' for that asking after so long
    deriving (Eq, Show)

-- | Where a session stands after something the server said.
data Step
    = Step Session [Effect]  -- ^ what to do, in order
    | SessionOver            -- ^ nothing is left to show
    | SessionBroken Text     -- ^ the server's account of it cannot be followed; why
    deriving (Eq, Show)

-- | Start following a session from the view its attach gave, with the
-- place among the connection's events its response named. 'Left' says
-- why a session has nothing to show.
attached :: SessionId -> Int -> View -> Either Text (Session, [Effect])
attached sid at view = case (view.activeWindow, activeWindowOf view) of
    (Nothing, _) -> Left "the session has no windows"
    (Just _, Nothing) -> Left missingWindow
    (Just _, Just _) -> Right (streams Session
        { sessionId = sid, view, titles = Map.empty
        , covered = at, heard = view.revision, droppedAt = 0
        , fetch = Settled, unfetched = Nothing, mirrored = [], asked = AskNo 0 })

-- | Take an event, with its place among the connection's events. One the
-- view already takes into account changes nothing, and neither does one
-- about another session.
applyEvent :: Int -> Event -> Session -> Step
applyEvent at event s = case event of
    SessionDestroyed sid | sid == s.sessionId -> SessionOver
    SessionEvent sid (TitleChanged bid title) | sid == s.sessionId ->
        Step s { titles = Map.insert bid title s.titles } []
    SessionEvent sid (BlockClosed bid) | sid == s.sessionId ->
        Step s { titles = Map.delete bid s.titles } []
    SessionEvent sid (ViewChanged revision) | sid == s.sessionId, at > s.covered ->
        refetch s { heard = max s.heard revision }
    EventDropped (Just sid) | sid == s.sessionId, at > s.covered ->
        refetch s { droppedAt = max s.droppedAt at }
    _ -> Step s []

-- | Take the view a fetch gave, with the place among the connection's
-- events its response named. A view older than the one held is not taken.
-- A session left with no window is over; one whose active window is not
-- among its windows cannot be followed.
applyView :: Int -> View -> Session -> Step
applyView at view s = case (held.view.activeWindow, activeWindowOf held.view) of
    (Nothing, _) -> SessionOver
    (Just _, Nothing) -> SessionBroken missingWindow
    (Just _, Just _) ->
        let (s', changes) = streams held
        in case refetch s' of
            Step s'' again -> Step s'' (changes <> again)
            other -> other
  where
    newer = view.revision >= s.view.revision
    held = s
        { view = if newer then view else s.view
        , covered = max s.covered at
        , fetch = Settled }

-- | Take the failure of a view's fetch, with the server's words for it. A
-- session that is gone cannot be viewed, and its end may not have been
-- told yet: whether it is still there is asked before anything is made
-- of the failure.
viewFailed :: Text -> Session -> Step
viewFailed why s = asking ListSessions s { fetch = Settled, unfetched = Just why }

-- | Take the sessions the server has, or why it would not say. After a
-- view's fetch failed, a session no longer among them is over, and one
-- still there cannot be followed.
applySessions :: Either Text [SessionEntry] -> Session -> Step
applySessions listed s = case s.unfetched of
    Nothing -> Step s []
    Just why -> case listed of
        Right sessions | all (\e -> e.sessionId /= s.sessionId) sessions -> SessionOver
        _ -> SessionBroken ("session.view: " <> why)

-- | How long an answer is waited for: as long as the server lets the
-- slowest of its requests run.
answerDeadline :: Micros
answerDeadline = seconds 30

-- | Take the end of the wait for an answer. A session whose view, or
-- whose server's sessions, were last asked for by that asking and have
-- not come cannot be followed.
unanswered :: AskNo -> Session -> Step
unanswered n s
    | n /= s.asked = Step s []
    | s.fetch == Fetching = silent "session.view"
    | Just _ <- s.unfetched = silent "session.list"
    | otherwise = Step s []
  where
    silent method = SessionBroken $
        "the Rex server did not answer " <> method <> " within " <> inSeconds answerDeadline

-- | Ask something of the server, with a deadline for its answer.
asking :: Effect -> Session -> Step
asking what s = Step s { asked = n } [what, ExpectAnswer n answerDeadline]
  where
    n = case s.asked of AskNo k -> AskNo (k + 1)

missingWindow :: Text
missingWindow = "the session's active window is not in its view"

-- | Ask for the view when events have told of more than it holds and it
-- is not already being asked for.
refetch :: Session -> Step
refetch s
    | stale && s.fetch == Settled = asking FetchView s { fetch = Fetching }
    | otherwise = Step s []
  where
    stale = s.heard > s.view.revision || s.droppedAt > s.covered

-- | Mirror exactly the terminals the active window draws.
streams :: Session -> (Session, [Effect])
streams s =
    ( s { mirrored = wanted }
    , map CloseStream (s.mirrored \\ wanted) <> map OpenStream (wanted \\ s.mirrored) )
  where
    wanted = nub
        [ b.blockId
        | Just w <- [activeWindowOf s.view], b <- shownBlocks w
        , b.creatorName == Just terminalCreator ]
