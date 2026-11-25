module Hat.Rex.PaneSpec (spec) where

import Data.List (mapAccumL)
import Data.Text (Text)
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

-- | Any events at all, in any order.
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
        , (1, News <$> elements [ProgramExited (Just 1), ProgramExited Nothing])
        , (1, pure (Unfollowable "bad message"))
        , (4, ConnectionEnded <$> oneof
            [ pure Lost, pure (Garbled "bad frame")
            , (\(code, reason) -> ClosedByServer Close { code, reason }) <$> elements
                [ (4000, "block closed"), (1000, ""), (1013, "data reconnect required")
                , (1001, "keepalive timeout"), (1011, "data provider failed") ] ])
        , (5, ThreadEnded <$> elements [Returned, Died "boom", Stopped])
        , (2, Settled . StreamNo <$> choose (0, 8))
        , (5, RetryDue . StreamNo <$> choose (0, 8))
        , (1, pure Unshown) ])
    shrink (Events es) = Events <$> shrinkList (const []) es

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

    describe "whatever happens" $ do
        prop "a stream is asked for again only so often in a row" $ \(Events es) ->
            let unsettled = filter (\case
                    Settled _ -> False
                    _ -> True) es
            in length [ () | AskTicket <- effectsOf unsettled ] <= length reopenDelays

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
                [ counterexample (show (e, phaseOf s', effects)) $ case phaseOf s' of
                    Retrying _ -> not (null [ () | RetryAfter {} <- effects ])
                    Over _ -> paneView s' /= ViewNothing && paneView s' /= ViewTerminal Nothing Nothing
                    Failed _ -> True
                    _ -> False
                | (s, e@(ThreadEnded _)) <- zip (scanl (\st ev -> fst (step st ev)) (fst opened) es) es
                , threadRuns (phaseOf s)
                , let (s', effects) = step s e ]
