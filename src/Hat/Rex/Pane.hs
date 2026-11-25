-- | One mirrored pane's life, as a client of a Rex server decides it: from
-- the ticket asked for it, through each stream of its terminal, to the
-- words it rests on when no more will come.
--
-- The machine is told everything that happens to the pane, the end of
-- each stream's thread included, and says what to do. It does nothing
-- itself and reads no clock: a wait is something it asks for and is told
-- the end of.
module Hat.Rex.Pane
    ( -- * State
      PaneState
    , Phase (..)
    , Screen (..)
    , Program (..)
    , phaseOf
    , terminalOf
      -- * Stepping
    , PaneEvent (..)
    , ConnectionEnd (..)
    , PaneEffect (..)
    , StreamNo (..)
    , Wait (..)
    , opened
    , step
    , threadRuns
      -- * What it decides by
    , StreamOutcome (..)
    , Began (..)
    , connectionOutcome
    , rejectOutcome
    , reopenDelays
    , settleDelay
    , ticketDeadline
    , welcomeDeadline
    , snapshotDeadline
      -- * Drawing
    , PaneView (..)
    , paneView
    ) where

import Data.Text (Text)
import Data.Text qualified as T

import Hat.Micros (Micros (..), inSeconds, seconds)
import Hat.Rex.Conn (Close (..))
import Hat.Rex.Control (RequestNo)
import Hat.Rex.Data (RejectReason (..), Ticket, rejectText)
import Hat.Rex.Mirror (PaneNews (..))
import Hat.Rex.Stream (Theme)
import Hat.Scope (ThreadEnd (..))

-- | A pane as its client holds it.
data PaneState = PaneState
    { phase :: Phase
    , screen :: Screen
    , reopened :: Int
        -- ^ how many times in a row a stream has been asked for again
        -- with none since lasting 'settleDelay'
    , stream :: StreamNo  -- ^ the stream asked for, running, or last run
    }
    deriving (Eq, Show)

-- | Which of a pane's streams one is, counted from 1 as they are asked
-- for.
newtype StreamNo = StreamNo Int
    deriving (Eq, Ord, Show)

-- | Where a pane stands. A stream's thread runs in exactly the phases
-- from 'Handshaking' to 'Finishing'.
data Phase
    = AwaitingTicket
    | Handshaking
    | AwaitingSnapshot
    | Mirroring
    | Finishing StreamOutcome
        -- ^ how the stream left off is known; its thread has yet to end
    | Retrying Text  -- ^ waiting to ask for a stream again; why the last ended
    | Over Text      -- ^ no more will come of the pane; why
    | Failed Text    -- ^ the pane cannot be mirrored; why
    | Dropped        -- ^ the view shows the pane no longer
    deriving (Eq, Show)

-- | The terminal a pane has to draw, from the stream running or an
-- earlier one.
data Screen
    = NoScreen
    | Screen StreamNo (Maybe Theme) Program
        -- ^ the one born of that stream's snapshot, with the default
        -- colours and the word of its program the stream last gave
    deriving (Eq, Show)

-- | The program in a terminal.
data Program
    = Running
    | Gone (Maybe Int)  -- ^ with its exit code, where it left one
    deriving (Eq, Show)

phaseOf :: PaneState -> Phase
phaseOf s = s.phase

-- | The stream whose terminal a pane has to draw.
terminalOf :: PaneState -> Maybe StreamNo
terminalOf s = case s.screen of
    NoScreen -> Nothing
    Screen k _ _ -> Just k

-- | Something that happened to a pane.
data PaneEvent
    = TicketCame RequestNo Ticket
        -- ^ the answer to that @data.connect@ request
    | TicketRefused Text
    | Welcomed
    | Refused RejectReason
    | HandshakeBroken Text  -- ^ no connection, or no handshake over it; why
    | SnapshotCame
    | SnapshotUndecodable Text
    | News PaneNews
    | Unfollowable Text     -- ^ the stream holds what cannot be read; what
    | ConnectionEnded ConnectionEnd
    | ThreadEnded ThreadEnd
        -- ^ the stream's thread is no more, and so its connection is
        -- closed
    | Settled StreamNo   -- ^ the wait 'SettleAfter' asked for, for that stream, is over
    | RetryDue StreamNo  -- ^ the wait 'RetryAfter' asked for, for that stream, is over
    | DeadlineDue StreamNo Wait
        -- ^ the wait 'DeadlineAfter' asked for, for that stream's wait, is over
    | Unshown       -- ^ the view no longer shows the pane
    deriving (Eq, Show)

-- | How a data connection ended.
data ConnectionEnd
    = ClosedByServer Close
    | Lost                  -- ^ with no close
    | Garbled Text          -- ^ what came was not WebSocket; how
    deriving (Eq, Show)

-- | Something for the pane's owner to do.
data PaneEffect
    = AskTicket
    | StartStream StreamNo RequestNo Ticket
        -- ^ run a thread for that stream, with the ticket that request
        -- got
    | StopStream  -- ^ stop the stream's thread
    | SettleAfter StreamNo Micros  -- ^ say 'Settled' for that stream after so long
    | RetryAfter StreamNo Micros   -- ^ say 'RetryDue' for that stream after so long
    | DeadlineAfter StreamNo Wait Micros
        -- ^ say 'DeadlineDue' for that stream's wait after so long
    deriving (Eq, Show)

-- | Something a pane waits for from the server with nothing to show
-- meanwhile.
data Wait
    = ForTicket    -- ^ the answer to @data.connect@
    | ForWelcome   -- ^ the data connection, and the answer to its hello
    | ForSnapshot  -- ^ the whole of the terminal's snapshot
    deriving (Eq, Show)

-- | A pane the view has begun to show.
opened :: (PaneState, [PaneEffect])
opened = asking PaneState
    { phase = AwaitingTicket, screen = NoScreen, reopened = 0, stream = StreamNo 1 }

-- | Ask for the ticket of a pane's stream.
asking :: PaneState -> (PaneState, [PaneEffect])
asking s = (s { phase = AwaitingTicket }, [AskTicket, DeadlineAfter s.stream ForTicket ticketDeadline])

-- | Whether a pane's stream had given its snapshot.
data Began = BeforeSnapshot | AfterSnapshot
    deriving (Eq, Show)

-- | How a stream left off; each with words for the user.
data StreamOutcome
    = StreamOver Text    -- ^ for good: the pane closed, or its stream ended
    | StreamCut Text     -- ^ short, having begun: another can be asked for
    | StreamBusy Text
        -- ^ refused because the server still holds this client's last
        -- stream of the pane: another can be asked for
    | StreamFailed Text  -- ^ the pane cannot be mirrored
    deriving (Eq, Show)

-- | What the end of a pane's data connection means. A stream is asked for
-- again only when it had begun: one cut short before its snapshot has
-- failed.
connectionOutcome :: Began -> ConnectionEnd -> StreamOutcome
connectionOutcome began = \case
    ClosedByServer c
        | c.code == 4000 || c.code == 1000 -> StreamOver (closed "ended" c)
        | stale c -> cut (closed "closed" c)
        | otherwise -> StreamFailed (closed "closed" c)
    Lost -> cut "the pane's data connection was lost"
    Garbled why -> StreamFailed why
  where
    stale c = (c.code == 1001 && c.reason == "keepalive timeout")
        || (c.code == 1013 && c.reason /= "data handshake rejected")
    cut why = case began of
        AfterSnapshot -> StreamCut why
        BeforeSnapshot -> StreamFailed (why <> ", before its snapshot came")
    closed how c = "the pane's stream " <> how <> ": "
        <> (if T.null c.reason then "" else c.reason <> " ")
        <> "(status " <> T.pack (show c.code) <> ")"

-- | What the server's refusal of a data connection means.
rejectOutcome :: RejectReason -> StreamOutcome
rejectOutcome = \case
    AlreadyConnected -> StreamBusy (rejectText AlreadyConnected)
    why -> StreamFailed (rejectText why)

-- | The waits before each time in a row a stream is asked for again.
-- After the last of them a pane's stream is not asked for again.
reopenDelays :: [Micros]
reopenDelays = map Micros [100_000, 200_000, 400_000, 800_000, 1_600_000]

-- | How long a stream has to go on past its snapshot for the next
-- asking-again to count as the first.
settleDelay :: Micros
settleDelay = Micros 10_000_000

-- | How long the answer to @data.connect@ is waited for: as long as the
-- server lets the slowest of its requests run.
ticketDeadline :: Micros
ticketDeadline = seconds 30

-- | How long a data connection is given to open and welcome its client:
-- twice what the server gives a client for its half of the handshake.
welcomeDeadline :: Micros
welcomeDeadline = seconds 10

-- | How long a snapshot is given to come whole. A terminal with a deep
-- scrollback has one of tens of megabytes, and 32 MB at 1 Mbit/s take
-- over four minutes.
snapshotDeadline :: Micros
snapshotDeadline = seconds 300

-- | Take what happened to a pane.
--
-- What comes too late to matter changes nothing: anything at all once the
-- pane is dropped, a ticket when none is awaited, a wait's end when what
-- it was for is past, and what a stream said before its end was decided.
-- A stream that says something out of turn is stopped, and fails the
-- pane.
--
-- A pane with nothing to show waits only so long for the server: a
-- ticket, a welcome or a snapshot that has not come by its deadline fails
-- the pane, its stream stopped, as every end before the snapshot does.
-- Nothing then suggests that asking again would be answered.
step :: PaneState -> PaneEvent -> (PaneState, [PaneEffect])
step s event = case s.phase of
    Dropped -> still
    _ -> case event of
        Unshown -> (s { phase = Dropped }, [ StopStream | threadRuns s.phase ])

        TicketCame n ticket -> case s.phase of
            AwaitingTicket ->
                ( s { phase = Handshaking }
                , [StartStream s.stream n ticket, DeadlineAfter s.stream ForWelcome welcomeDeadline] )
            _ -> still
        TicketRefused why -> case s.phase of
            AwaitingTicket -> rest (Failed ("data.connect: " <> why))
            _ -> still

        Welcomed -> said "it was welcomed" $ \case
            Handshaking -> Just
                ( s { phase = AwaitingSnapshot }
                , [DeadlineAfter s.stream ForSnapshot snapshotDeadline] )
            _ -> Nothing
        Refused why -> said "it was refused" $ \case
            Handshaking -> Just (finishing (rejectOutcome why))
            _ -> Nothing
        HandshakeBroken why -> said "it had no handshake" $ \case
            Handshaking -> Just (finishing (StreamFailed why))
            _ -> Nothing
        SnapshotCame -> said "its snapshot came" $ \case
            AwaitingSnapshot -> Just
                ( s { phase = Mirroring, screen = Screen s.stream Nothing Running }
                , [SettleAfter s.stream settleDelay] )
            _ -> Nothing
        SnapshotUndecodable why -> said "its snapshot could not be read" $ \case
            AwaitingSnapshot -> Just (finishing (StreamFailed why))
            _ -> Nothing
        News news -> said "it had news" $ \case
            Mirroring -> Just (s { screen = told news s.screen }, [])
            _ -> Nothing
        Unfollowable why -> said "it could not be followed" $ \case
            Mirroring -> Just (finishing (StreamFailed why))
            _ -> Nothing
        ConnectionEnded end -> said "its connection ended" $ \case
            Handshaking -> Just (finishing (connectionOutcome BeforeSnapshot end))
            AwaitingSnapshot -> Just (finishing (connectionOutcome BeforeSnapshot end))
            Mirroring -> Just (finishing (connectionOutcome AfterSnapshot end))
            _ -> Nothing

        ThreadEnded end -> case s.phase of
            Finishing outcome -> after outcome
            phase | threadRuns phase -> after . StreamFailed $ case end of
                Died why -> "the pane's stream failed: " <> why
                Returned -> "the pane's stream stopped without a word"
                Stopped -> "the pane's stream was stopped"
            _ -> still

        Settled n -> case s.phase of
            Mirroring | n == s.stream -> (s { reopened = 0 }, [])
            _ -> still
        RetryDue n -> case s.phase of
            Retrying _ | n == s.stream -> asking s { stream = next }
            _ -> still
        DeadlineDue n wait | n /= s.stream -> still
                           | otherwise -> case (wait, s.phase) of
            (ForTicket, AwaitingTicket) -> rest . Failed $
                "the Rex server did not answer data.connect within " <> inSeconds ticketDeadline
            (ForWelcome, Handshaking) -> overdue $
                "the pane's data connection was not welcomed within " <> inSeconds welcomeDeadline
            (ForSnapshot, AwaitingSnapshot) -> overdue $
                "the pane's snapshot did not come within " <> inSeconds snapshotDeadline
            (ForTicket, _) -> still
            (ForWelcome, _) -> still
            (ForSnapshot, _) -> still
  where
    still = (s, [])
    next = case s.stream of StreamNo k -> StreamNo (k + 1)
    rest phase = (s { phase }, [])
    finishing outcome = rest (Finishing outcome)
    overdue why = (s { phase = Finishing (StreamFailed why) }, [StopStream])
    -- Take what a stream's thread said, by what it means in the phases
    -- it can be said in.
    said what expected = case expected s.phase of
        Just stepped -> stepped
        Nothing -> case s.phase of
            Finishing _ -> still
            phase | threadRuns phase ->
                ( s { phase = Finishing (StreamFailed ("the pane's stream said " <> what <> " out of turn")) }
                , [StopStream] )
            _ -> still
    -- The stream's thread has ended: rest, or ask again.
    after = \case
        StreamOver why -> rest (Over why)
        StreamFailed why -> rest (Failed why)
        StreamCut why -> again why
        StreamBusy why -> again why
    again why = case drop s.reopened reopenDelays of
        wait : _ -> (s { phase = Retrying why, reopened = s.reopened + 1 }, [RetryAfter s.stream wait])
        [] -> rest (Failed (why <> "; asking for it again did not help"))
    told news = \case
        NoScreen -> NoScreen
        Screen k theme program -> case news of
            NewTheme t -> Screen k (Just t) program
            ProgramExited code -> Screen k theme (Gone code)

-- | Whether a stream's thread runs in a phase.
threadRuns :: Phase -> Bool
threadRuns = \case
    Handshaking -> True
    AwaitingSnapshot -> True
    Mirroring -> True
    Finishing _ -> True
    AwaitingTicket -> False
    Retrying _ -> False
    Over _ -> False
    Failed _ -> False
    Dropped -> False

-- | What a pane draws.
data PaneView
    = ViewNothing  -- ^ nothing yet
    | ViewTerminal (Maybe Theme) (Maybe Text)
        -- ^ its terminal in those default colours, with a line about it
        -- for its last row
    | ViewNotice Text
    deriving (Eq, Show)

-- | A pane at rest says why: over its terminal's last row when it has a
-- terminal, in its place when it has none. A terminal whose program is
-- gone says that, in tmux's words for a dead pane, while its stream goes
-- on. A pane waiting to ask for its stream again and with no terminal
-- says why it waits.
paneView :: PaneState -> PaneView
paneView s = case (s.phase, s.screen) of
    (Failed why, _) -> ViewNotice why
    (Over why, NoScreen) -> ViewNotice why
    (Over why, Screen _ theme _) -> ViewTerminal theme (Just why)
    (Retrying why, NoScreen) -> ViewNotice (why <> "; asking for it again")
    (_, NoScreen) -> ViewNothing
    (_, Screen _ theme program) -> ViewTerminal theme $ case program of
        Running -> Nothing
        Gone (Just code) -> Just ("Pane is dead (status " <> T.pack (show code) <> ")")
        Gone Nothing -> Just "Pane is dead"
