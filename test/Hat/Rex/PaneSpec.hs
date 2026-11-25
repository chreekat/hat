module Hat.Rex.PaneSpec (spec) where

import Data.List (isPrefixOf, mapAccumL)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

import Hat.Micros (Micros (..))
import Hat.Rex.Conn (Close (..))
import Hat.Rex.Control (RequestNo (..))
import Hat.Rex.Data (RejectReason (..), Ticket, ticketFromText)
import Hat.Rex.Mirror (PaneNews (..))
import Hat.Rex.Pane
import Hat.Scope (ThreadEnd (..))

ticket :: Ticket
ticket = either (error . show) id (ticketFromText "AAAAAAAAAAAAAAAAAAAAAA")

-- | The pane after these events from its opening, and what each called for.
run :: [PaneEvent] -> (PaneState, [[PaneEffect]])
run = mapAccumL step (fst opened)

phaseAfter :: [PaneEvent] -> Phase
phaseAfter = phaseOf . fst . run

-- | What the events called for, the deadlines they set aside.
effectsOf :: [PaneEvent] -> [PaneEffect]
effectsOf = concatMap undated . snd . run

-- | What the last of the events called for, the deadlines it set aside.
lastEffects :: [PaneEvent] -> [PaneEffect]
lastEffects = undated . last . snd . run

undated :: [PaneEffect] -> [PaneEffect]
undated = filter $ \case
    DeadlineAfter {} -> False
    _ -> True

closed :: Int -> Text -> PaneEvent
closed code reason = ConnectionEnded (ClosedByServer Close { code = fromIntegral code, reason })

-- | The events of a stream that gets as far as mirroring.
mirroring :: [PaneEvent]
mirroring = [TicketCame (RequestNo 3) ticket, Welcomed, SnapshotCame]

-- | A stream that begins and is then cut short, its thread ending.
cutShort :: [PaneEvent]
cutShort = mirroring <> [ConnectionEnded Lost, ThreadEnded Returned]

-- | Any events at all, in any order: what cannot happen among them.
newtype Events = Events [PaneEvent]
    deriving (Show)

instance Arbitrary Events where
    arbitrary = Events <$> listOf (frequency
        [ (4, pure (TicketCame (RequestNo 3) ticket))
        , (1, pure (TicketRefused "no"))
        , (4, pure Welcomed)
        , (1, Refused <$> elements [TicketInvalid, AlreadyConnected, StreamUnavailable, UnknownReason 9])
        , (1, pure (HandshakeBroken "no connection"))
        , (4, pure SnapshotCame)
        , (1, pure (SnapshotUndecodable "bad"))
        , (1, News <$> genNews)
        , (1, pure (Unfollowable "bad message"))
        , (4, ConnectionEnded <$> genEnd)
        , (5, ThreadEnded <$> elements [Returned, Died "boom", Stopped])
        , (2, Settled . StreamNo <$> choose (0, 8))
        , (5, RetryDue . StreamNo <$> choose (0, 8))
        , (2, DeadlineDue . StreamNo <$> choose (0, 8) <*> elements [ForTicket, ForWelcome, ForSnapshot])
        , (1, pure Unshown) ])
    shrink (Events es) = Events <$> shrinkList (const []) es

genNews :: Gen PaneNews
genNews = elements [ProgramExited (Just 1), ProgramExited Nothing]

-- | An end that leaves a stream that had begun to be asked for again.
genCut :: Gen ConnectionEnd
genCut = elements
    [ Lost
    , ClosedByServer Close { code = 1013, reason = "data reconnect required" }
    , ClosedByServer Close { code = 1001, reason = "keepalive timeout" } ]

genEnd :: Gen ConnectionEnd
genEnd = frequency
    [ (3, genCut)
    , (2, elements
        [ Garbled "bad frame"
        , ClosedByServer Close { code = 4000, reason = "block closed" }
        , ClosedByServer Close { code = 1000, reason = "" }
        , ClosedByServer Close { code = 1011, reason = "data provider failed" } ]) ]

-- | How the server answers a @data.connect@.
data Answer = Given | Denied | Unanswered
    deriving (Show)

-- | What a stream's thread says, in turn, and how it then ends: every
-- thread says only what the one in "Hat.Client.Rex" can, in its order.
data Story = Story [PaneEvent] StoryEnd
    deriving (Show)

data StoryEnd
    = Ends ThreadEnd
    | Hangs  -- ^ the thread says no more and does not end, unless stopped
    deriving (Show)

-- | What happens next to a pane.
data Move
    = Advance
        -- ^ what the pane waits on comes: the answer to its
        -- @data.connect@, the next thing its stream's thread says or
        -- that thread's end, or the end of its wait to ask again
    | Last      -- ^ the stream mirrored has gone on for its settling wait
    | Fire Int  -- ^ one of the waits asked for and not yet over is over
    | Unshow
    deriving (Show)

-- | A world for a pane to live in: the answer each @data.connect@ gets,
-- the story of each stream started, and what happens when. A pane driven
-- by one is told only what its own effects make possible.
data Script = Script [Answer] [Story] [Move]
    deriving (Show)

instance Arbitrary Script where
    arbitrary = frequency [(3, script mixed), (2, script cutting), (1, script stalling)]
      where
        script (answer, story, move) = sized $ \n -> Script
            <$> vectorOf (2 + n `div` 4) answer
            <*> vectorOf (2 + n `div` 4) story
            <*> vectorOf (4 * n) move
        mixed =
            ( frequency [(8, pure Given), (1, pure Denied), (1, pure Unanswered)]
            , genStory
            , frequency [(16, pure Advance), (2, pure Last), (2, Fire <$> choose (0, 20)), (1, pure Unshow)] )
        -- A server that goes on cutting its streams short.
        cutting =
            ( pure Given
            , (`Story` Ends Returned) <$> oneof
                [ (\end -> [Welcomed, SnapshotCame, ConnectionEnded end]) <$> genCut
                , pure [Refused AlreadyConnected] ]
            , frequency [(40, pure Advance), (4, pure Last), (1, Fire <$> choose (0, 20))] )
        -- A server that goes quiet.
        stalling =
            ( frequency [(2, pure Given), (1, pure Unanswered)]
            , (`Story` Hangs) <$> elements [[], [Welcomed], [Welcomed, SnapshotCame]]
            , frequency [(3, pure Advance), (2, Fire <$> choose (0, 20))] )
    shrink (Script answers stories moves) =
        [ Script answers stories ms | ms <- shrinkList (const []) moves ]
            <> [ Script answers ss moves | ss <- shrinkList shrinkStory stories ]
            <> [ Script as stories moves | as <- shrinkList (const []) answers ]
      where
        shrinkStory (Story said end) = [ Story (take n said) Hangs | n <- [0 .. length said - 1] ]
            <> [ Story said (Ends Returned) | Hangs <- [end] ]

genStory :: Gen Story
genStory = do
    whole <- frequency
        [ (1, (\why -> [Refused why])
            <$> elements [TicketInvalid, AlreadyConnected, StreamUnavailable, UnknownReason 9])
        , (1, pure [HandshakeBroken "no connection"])
        , (1, (\end -> [ConnectionEnded end]) <$> genEnd)
        , (1, (\end -> [Welcomed, ConnectionEnded end]) <$> genEnd)
        , (1, pure [Welcomed, SnapshotUndecodable "bad"])
        , (8, do
            news <- listOf (News <$> genNews)
            end <- frequency [(6, ConnectionEnded <$> genEnd), (1, pure (Unfollowable "bad message"))]
            pure ([Welcomed, SnapshotCame] <> news <> [end])) ]
    frequency
        [ (8, pure (Story whole (Ends Returned)))
        -- A thread that says nothing of its connection's end.
        , (2, Story <$> (take <$> choose (0, length whole - 1) <*> pure whole)
            <*> elements [Ends (Died "boom"), Ends Returned, Hangs]) ]

-- | A pane and the world about it.
data World = World
    { pane :: PaneState
    , asked :: Maybe Answer
        -- ^ how the @data.connect@ under way will be answered
    , thread :: Maybe (StreamNo, [PaneEvent], StoryEnd)
        -- ^ the stream whose thread runs, with what it has yet to say
    , mirrors :: Bool
        -- ^ whether that thread has given its snapshot and said nothing
        -- of its end
    , waits :: [PaneEvent]  -- ^ the ends of the waits asked for and not yet over
    , asks :: Int           -- ^ how many times @data.connect@ has been asked
    , awaits :: Maybe (StreamNo, Wait)
        -- ^ what the pane waits for with nothing to show, of which stream
    , answers :: [Answer]
    , stories :: [Story]
    }

-- | One thing that happened to a driven pane.
data Stepped = Stepped
    { before :: PaneState
    , event :: PaneEvent
    , effects :: [PaneEffect]
    , after :: World
    , lasted :: Bool
        -- ^ whether this was the end of a stream's settling wait, the
        -- stream still mirroring
    , overlapped :: Bool  -- ^ whether a stream was started while one's thread ran
    , stale :: Bool
        -- ^ whether this was the end of a wait for what was already past
    }

-- | Live a script from a pane's opening.
drive :: Script -> [Stepped]
drive (Script answers0 stories0 moves) = go world0 moves
  where
    (world0, _) = enact (snd opened) World
        { pane = fst opened, asked = Nothing, thread = Nothing, mirrors = False, waits = []
        , asks = 0, awaits = Nothing
        , answers = answers0, stories = stories0 }
    go w = \case
        [] -> []
        m : rest -> case happening m w of
            Nothing -> go w rest
            Just (event, lasted, heard) ->
                let (pane, effects) = step heard.pane event
                    (world, overlapped) = enact effects heard { pane }
                    stale = case event of
                        Settled _ -> not lasted
                        DeadlineDue k wait -> w.awaits /= Just (k, wait)
                        _ -> False
                in Stepped { before = w.pane, event, effects, after = world, lasted, overlapped, stale }
                    : go world rest
    -- What a move makes happen, whether a stream has lasted by it, and the
    -- world with it told.
    happening m w = case m of
        Unshow -> Just (Unshown, False, w)
        Last -> case break settles w.waits of
            (earlier, event : later) -> Just (event, True, w { waits = earlier <> later })
            _ -> Nothing
        Fire i -> case splitAt (i `mod` max 1 (length w.waits)) w.waits of
            (earlier, event : later) -> Just (event, settles event, w { waits = earlier <> later })
            _ -> Nothing
        Advance -> case (w.asked, w.thread) of
            (Just Given, _) -> Just
                ( TicketCame (RequestNo 3) ticket, False
                , w { asked = Nothing, awaits = fmap (ForWelcome <$) w.awaits } )
            (Just Denied, _) -> Just (TicketRefused "no", False, w { asked = Nothing, awaits = Nothing })
            (Just Unanswered, _) -> Nothing
            (Nothing, Just (k, event : later, end)) -> Just
                ( event, False
                , w { thread = Just (k, later, end)
                    , mirrors = case event of
                        SnapshotCame -> True
                        News _ -> w.mirrors
                        _ -> False
                    , awaits = case event of
                        Welcomed -> Just (k, ForSnapshot)
                        _ -> Nothing } )
            (Nothing, Just (_, [], Ends end)) ->
                Just (ThreadEnded end, False, w { thread = Nothing, mirrors = False, awaits = Nothing })
            (Nothing, Just (_, [], Hangs)) -> Nothing
            (Nothing, Nothing) -> case break retries w.waits of
                (earlier, event : later) -> Just (event, False, w { waits = earlier <> later })
                _ -> Nothing
      where
        settles = \case
            Settled k -> w.mirrors && fmap (\(n, _, _) -> n) w.thread == Just k
            _ -> False
        retries = \case
            RetryDue _ -> True
            _ -> False
    -- The world once a pane's effects are carried out, and whether one
    -- started a stream beside a running one.
    enact effects w = foldl (\(v, overlapped) -> \case
        AskTicket ->
            ( v { asked = Just (headOr Unanswered v.answers), answers = drop 1 v.answers
                , asks = v.asks + 1, awaits = Just (StreamNo (v.asks + 1), ForTicket) }
            , overlapped )
        StartStream k _ _ ->
            let Story said end = headOr (Story [] Hangs) v.stories
            in (v { thread = Just (k, said, end), mirrors = False, stories = drop 1 v.stories }
               , overlapped || isJust v.thread)
        -- A thread stopped may have said one thing more before it knew.
        StopStream ->
            ( v { thread = (\(k, said, _) -> (k, take 1 said, Ends Stopped)) <$> v.thread, mirrors = False
                , awaits = Nothing }
            , overlapped )
        SettleAfter k _ -> (v { waits = v.waits <> [Settled k] }, overlapped)
        RetryAfter k _ -> (v { waits = v.waits <> [RetryDue k] }, overlapped)
        DeadlineAfter k wait _ -> (v { waits = v.waits <> [DeadlineDue k wait] }, overlapped))
        (w, False) effects
    headOr d = fromMaybe d . listToMaybe

-- | The events of a driven pane's life, for a failure's report.
told :: [Stepped] -> Property -> Property
told steps = counterexample (unlines (map (show . (.event)) steps))

spec :: Spec
spec = describe "Rex pane" $ do
    describe "a stream" $ do
        it "is started with the ticket asked for at the pane's opening" $ do
            undated (snd opened) `shouldBe` [AskTicket]
            effectsOf [TicketCame (RequestNo 3) ticket] `shouldBe` [StartStream (StreamNo 1) (RequestNo 3) ticket]

        it "is mirrored once welcomed and its snapshot has come" $ do
            phaseAfter mirroring `shouldBe` Mirroring
            paneView (fst (run mirroring)) `shouldBe` ViewTerminal Nothing Nothing

        it "that says something out of turn is stopped, and fails the pane" $ do
            let twice = run (mirroring <> [SnapshotCame])
            last (snd twice) `shouldBe` [StopStream]
            paneView (fst (run (mirroring <> [SnapshotCame, ConnectionEnded Lost, ThreadEnded Stopped])))
                `shouldBe` ViewNotice "the pane's stream said its snapshot came out of turn"

        it "is not started for a ticket that comes while one runs" $
            effectsOf (mirroring <> [TicketCame (RequestNo 4) ticket]) `shouldBe`
                [StartStream (StreamNo 1) (RequestNo 3) ticket, SettleAfter (StreamNo 1) settleDelay]

    describe "a pane with no ticket" $
        it "says why" $
            paneView (fst (run [TicketRefused "block not found"]))
                `shouldBe` ViewNotice "data.connect: block not found"

    describe "a pane with nothing to show yet" $ do
        let one = StreamNo 1
            deadlines events = [ (k, wait, d) | DeadlineAfter k wait d <- concat (snd opened : snd (run events)) ]

        it "has a deadline for its ticket, its welcome and its snapshot, each as the wait begins" $
            deadlines mirroring `shouldBe`
                [ (one, ForTicket, ticketDeadline), (one, ForWelcome, welcomeDeadline)
                , (one, ForSnapshot, snapshotDeadline) ]

        it "says that the server did not answer, when its ticket has not come by the deadline" $ do
            let (s, effects) = run [DeadlineDue one ForTicket]
            effects `shouldBe` [[]]
            paneView s `shouldBe` ViewNotice "the Rex server did not answer data.connect within 30 s"

        it "has its stream stopped and says why, when the welcome has not come by the deadline" $ do
            let waiting = [TicketCame (RequestNo 3) ticket, DeadlineDue one ForWelcome]
            last (snd (run waiting)) `shouldBe` [StopStream]
            paneView (fst (run waiting)) `shouldBe` ViewNothing
            paneView (fst (run (waiting <> [ThreadEnded Stopped])))
                `shouldBe` ViewNotice "the pane's data connection was not welcomed within 10 s"

        it "has its stream stopped and says why, when the snapshot has not come by the deadline" $ do
            let waiting = [TicketCame (RequestNo 3) ticket, Welcomed, DeadlineDue one ForSnapshot]
            last (snd (run waiting)) `shouldBe` [StopStream]
            -- What the stream had said before it was stopped changes nothing.
            paneView (fst (run (waiting <> [SnapshotCame, ThreadEnded Stopped])))
                `shouldBe` ViewNotice "the pane's snapshot did not come within 300 s"

        it "is not failed by a deadline for a wait that is over, or of an earlier stream" $ do
            let late = [ DeadlineDue one wait | wait <- [ForTicket, ForWelcome, ForSnapshot] ]
            run (mirroring <> late) `shouldBe` (fst (run mirroring), snd (run mirroring) <> [[], [], []])
            let reasked = cutShort <> [RetryDue one]
            lastEffects (reasked <> [DeadlineDue one ForTicket]) `shouldBe` []
            phaseAfter (reasked <> [DeadlineDue one ForTicket]) `shouldBe` AwaitingTicket

    describe "the end of a connection" $ do
        let close code reason = ClosedByServer Close { code, reason }

        it "is for good when the block closed or the stream finished, before its snapshot or after" $ do
            connectionOutcome AfterSnapshot (close 4000 "block closed")
                `shouldBe` StreamOver "the pane's stream ended: block closed (status 4000)"
            connectionOutcome BeforeSnapshot (close 1000 "")
                `shouldBe` StreamOver "the pane's stream ended: (status 1000)"

        it "leaves a stream that had begun to be asked for again" $ do
            connectionOutcome AfterSnapshot (close 1013 "data reconnect required")
                `shouldBe` StreamCut "the pane's stream closed: data reconnect required (status 1013)"
            connectionOutcome AfterSnapshot (close 1001 "keepalive timeout")
                `shouldBe` StreamCut "the pane's stream closed: keepalive timeout (status 1001)"
            connectionOutcome AfterSnapshot Lost `shouldBe` StreamCut "the pane's data connection was lost"

        it "is a failure before the stream's snapshot" $ do
            connectionOutcome BeforeSnapshot (close 1013 "data reconnect required") `shouldBe` StreamFailed
                "the pane's stream closed: data reconnect required (status 1013), before its snapshot came"
            connectionOutcome BeforeSnapshot Lost
                `shouldBe` StreamFailed "the pane's data connection was lost, before its snapshot came"

        it "is a failure with the server's reason for any other close" $ do
            connectionOutcome AfterSnapshot (close 1011 "data provider failed")
                `shouldBe` StreamFailed "the pane's stream closed: data provider failed (status 1011)"
            connectionOutcome AfterSnapshot (close 1001 "data provider canceled")
                `shouldBe` StreamFailed "the pane's stream closed: data provider canceled (status 1001)"
            connectionOutcome AfterSnapshot (close 1013 "data handshake rejected")
                `shouldBe` StreamFailed "the pane's stream closed: data handshake rejected (status 1013)"
            connectionOutcome AfterSnapshot (Garbled "bad frame") `shouldBe` StreamFailed "bad frame"

    describe "a stream cut short after it began" $ do
        it "is asked for again after a wait, once its thread has ended" $ do
            effectsOf (mirroring <> [ConnectionEnded Lost]) `shouldNotContain` [RetryAfter (StreamNo 1) (Micros 100_000)]
            lastEffects cutShort `shouldBe` [RetryAfter (StreamNo 1) (Micros 100_000)]
            lastEffects (cutShort <> [RetryDue (StreamNo 1)]) `shouldBe` [AskTicket]

        it "keeps its terminal on show while it is asked for again" $
            paneView (fst (run cutShort)) `shouldBe` ViewTerminal Nothing Nothing

        it "shows the terminal of the stream whose snapshot came last" $ do
            let reasked = cutShort <> [RetryDue (StreamNo 1), TicketCame (RequestNo 4) ticket, Welcomed]
            terminalOf (fst opened) `shouldBe` Nothing
            terminalOf (fst (run reasked)) `shouldBe` Just (StreamNo 1)
            terminalOf (fst (run (reasked <> [SnapshotCame]))) `shouldBe` Just (StreamNo 2)
            -- A snapshot that came as its stream was stopped is not shown.
            terminalOf (fst (run (reasked <> [DeadlineDue (StreamNo 2) ForSnapshot, SnapshotCame])))
                `shouldBe` Just (StreamNo 1)

        it "forgets the last stream's colours and its program's end when a new snapshot comes" $ do
            let dead = mirroring <> [News (ProgramExited Nothing), ConnectionEnded Lost, ThreadEnded Returned]
            paneView (fst (run dead)) `shouldBe` ViewTerminal Nothing (Just "Pane is dead")
            paneView (fst (run (dead <> [RetryDue (StreamNo 1), TicketCame (RequestNo 4) ticket, Welcomed, SnapshotCame])))
                `shouldBe` ViewTerminal Nothing Nothing

        it "is not asked for again by a wait that was for an earlier stream" $
            lastEffects (cutShort <> [RetryDue (StreamNo 0)]) `shouldBe` []

        it "waits longer each time in a row, then rests on why the last ended" $ do
            let oneMore = [RetryDue (StreamNo 1), TicketCame (RequestNo 4) ticket, Welcomed, SnapshotCame, ConnectionEnded Lost, ThreadEnded Returned]
                rounds n = cutShort <> concat (replicate n oneMore)
                -- The stream's number goes up with each one started.
                renumbered = snd . mapAccumL (\k e -> case e of
                    RetryDue _ -> (k + 1, RetryDue (StreamNo k))
                    other -> (k, other)) (1 :: Int)
                waits n = [ w | RetryAfter _ w <- effectsOf (renumbered (rounds n)) ]
            waits 4 `shouldBe` reopenDelays
            waits 9 `shouldBe` reopenDelays
            paneView (fst (run (renumbered (rounds 5)))) `shouldBe`
                ViewNotice "the pane's data connection was lost; asking for it again did not help"

        it "counts from the first again once a stream has lasted" $ do
            let lasted = cutShort <> [RetryDue (StreamNo 1), TicketCame (RequestNo 4) ticket, Welcomed, SnapshotCame, Settled (StreamNo 2)
                    , ConnectionEnded Lost, ThreadEnded Returned]
            lastEffects lasted `shouldBe` [RetryAfter (StreamNo 2) (Micros 100_000)]

        it "counts on when the stream that lasted was an earlier one" $ do
            let stale = cutShort <> [RetryDue (StreamNo 1), TicketCame (RequestNo 4) ticket, Welcomed, SnapshotCame
                    , Settled (StreamNo 1), ConnectionEnded Lost, ThreadEnded Returned]
            lastEffects stale `shouldBe` [RetryAfter (StreamNo 2) (Micros 200_000)]

    describe "a stream refused" $ do
        it "is asked for again when the server still holds the client's last stream of the pane" $
            effectsOf [TicketCame (RequestNo 3) ticket, Refused AlreadyConnected, ThreadEnded Returned]
                `shouldBe` [StartStream (StreamNo 1) (RequestNo 3) ticket, RetryAfter (StreamNo 1) (Micros 100_000)]

        it "fails the pane for any other reason" $
            paneView (fst (run [TicketCame (RequestNo 3) ticket, Refused TicketInvalid, ThreadEnded Returned]))
                `shouldBe` ViewNotice "the data ticket was unknown, expired or already used"

    describe "a stream that ends for good" $ do
        it "leaves its terminal on show with why on its last row" $
            paneView (fst (run (mirroring <> [closed 1000 "", ThreadEnded Returned])))
                `shouldBe` ViewTerminal Nothing (Just "the pane's stream ended: (status 1000)")

        it "says why in the pane's place when no terminal came" $
            paneView (fst (run [TicketCame (RequestNo 3) ticket, Welcomed, closed 1000 "", ThreadEnded Returned]))
                `shouldBe` ViewNotice "the pane's stream ended: (status 1000)"

    describe "a stream's thread that ends with no word of its connection" $
        it "fails the pane with how it ended" $ do
            paneView (fst (run (mirroring <> [ThreadEnded (Died "boom")])))
                `shouldBe` ViewNotice "the pane's stream failed: boom"
            paneView (fst (run [TicketCame (RequestNo 3) ticket, ThreadEnded Returned]))
                `shouldBe` ViewNotice "the pane's stream stopped without a word"

    describe "a terminal's news" $
        it "is drawn: a program gone as tmux says it of a dead pane" $
            paneView (fst (run (mirroring <> [News (ProgramExited (Just 3))])))
                `shouldBe` ViewTerminal Nothing (Just "Pane is dead (status 3)")

    describe "a pane the view shows no longer" $ do
        it "has its stream stopped, if one runs" $ do
            last (snd (run (mirroring <> [Unshown]))) `shouldBe` [StopStream]
            last (snd (run (cutShort <> [Unshown]))) `shouldBe` []

        prop "calls for nothing more, whatever happens" $ \(Events pre) (Events post) ->
            let (s, _) = run (pre <> [Unshown])
                (s', effects) = mapAccumL step s post
            in phaseOf s' === Dropped .&&. concat effects === []

    describe "whatever happens, even what cannot" $ do
        prop "one stream runs at a time" $ \(Events es) ->
            let -- Whether a stream's thread runs, after each event.
                (_, overlaps) = mapAccumL (\(s, running) e ->
                    let (s', effects) = step s e
                        started = not (null [ () | StartStream {} <- effects ])
                        ended = case e of
                            ThreadEnded _ -> True
                            _ -> False
                    in ((s', (running && not ended) || started), running && not ended && started))
                    (fst opened, False) es
            in overlaps === map (const False) es

        prop "a stream's thread that has ended leaves the pane at rest with why, or waiting to ask again" $
            \(Events es) -> conjoin
                [ counterexample (show (e, phaseOf s', effects)) $ rested s' effects
                | (s, e@(ThreadEnded _)) <- zip (scanl (\st ev -> fst (step st ev)) (fst opened) es) es
                , threadRuns (phaseOf s)
                , let (s', effects) = step s e ]

    describe "in any world its effects make" $ do
        prop "a stream is asked for again only so often in a row, each time after a longer wait" $
            \script ->
                let steps = drive script
                    -- The waits asked for in a row, no stream since having lasted.
                    (_, rows) = mapAccumL (\row step' ->
                        let row' = (if step'.lasted then [] else row) <> [ d | RetryAfter _ d <- step'.effects ]
                        in (row', row')) [] steps
                    gaveUp = or
                        [ "asking for it again did not help" `T.isSuffixOf` why
                        | step' <- steps, Failed why <- [phaseOf step'.after.pane] ]
                in checkCoverage . cover 5 gaveUp "asked for again as often as is allowed, then not" .
                    cover 2 (not (null [ () | step' <- dropWhile (not . (.lasted)) steps, RetryAfter {} <- step'.effects ]))
                        "asked for again after a stream that lasted" .
                    told steps $ conjoin [ counterexample (show row) (row `isPrefixOf` reopenDelays) | row <- rows ]

        prop "one stream runs at a time" $ \script ->
            let steps = drive script
            in told steps (property (not (any (.overlapped) steps)))

        prop "a stream's thread that has ended leaves the pane at rest with why, or waiting to ask again" $
            \script ->
                let steps = drive script
                in told steps $ conjoin
                    [ counterexample (show (step'.event, phaseOf step'.after.pane)) $
                        rested step'.after.pane step'.effects
                    | step'@Stepped { event = ThreadEnded _ } <- steps, threadRuns (phaseOf step'.before) ]

        prop "the end of a wait for what is already past changes nothing" $ \script ->
            let steps = drive script
            in checkCoverage . cover 10 (any (.stale) steps) "a wait ended late" . told steps $ conjoin
                [ counterexample (show step'.event) $
                    (step'.after.pane, step'.effects) === (step'.before, [])
                | step' <- steps, step'.stale ]

        prop "a pane is always owed what would move it, until it rests" $ \script ->
            let steps = drive script
                owed w = case phaseOf w.pane of
                    AwaitingTicket -> waited
                    Handshaking -> waited && runs
                    AwaitingSnapshot -> waited && runs
                    Mirroring -> runs
                    Finishing _ -> ending
                    Retrying _ -> waited
                    Over _ -> isNothing w.thread
                    Failed _ -> isNothing w.thread
                    Dropped -> isNothing w.thread || ending
                  where
                    -- A wait not yet over whose end would move the pane.
                    waited = any (\e -> fst (step w.pane e) /= w.pane) w.waits
                    runs = isJust w.thread
                    ending = case w.thread of
                        Just (_, _, Ends _) -> True
                        _ -> False
                overdue = or
                    [ " within " `T.isInfixOf` why | step' <- steps, Failed why <- [phaseOf step'.after.pane] ]
            in checkCoverage . cover 5 overdue "a wait outlasted its deadline" . told steps $ conjoin
                [ counterexample (show (step'.event, phaseOf step'.after.pane)) (owed step'.after)
                | step' <- steps ]
  where
    -- Whether a pane rests with why, or waits to ask again.
    rested s effects = case phaseOf s of
        Retrying _ -> not (null [ () | RetryAfter {} <- effects ])
        Over _ -> paneView s /= ViewNothing && paneView s /= ViewTerminal Nothing Nothing
        Failed _ -> True
        _ -> False
