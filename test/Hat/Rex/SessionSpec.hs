module Hat.Rex.SessionSpec (spec) where

import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec

import Hat.Rex.Conn (Close (..))
import Hat.Rex.Control
import Hat.Rex.Session
import Hat.Rex.View

sid :: SessionId
sid = SessionId "session:1"

terminal :: Text -> Block
terminal n = Block { blockId = BlockId n, creatorName = Just terminalCreator }

-- | A window of the given blocks side by side.
window :: Text -> [Block] -> Window
window n blocks = Window
    { windowId = WindowId n, label = n, focusedBlock = Nothing, zoomedBlock = Nothing
    , layers = [Layer
        { placement = Tiled, presentation = Shown
        , layout = case map (Pane . (.blockId)) blocks of
            [] -> Nothing
            ps -> Just (foldr1 (Split Horizontal 0.5) ps)
        , blocks }] }

viewAt :: Int -> Text -> [Window] -> View
viewAt revision active windows = View
    { revision, label = "main", activeWindow = Just (WindowId active), windows }

-- | The session next attaching with the given view, its response having
-- named event 10.
follow :: View -> Session
follow v = either (error . show) fst (attached sid 10 v)

-- | A view of revision 3: window w1 with panes a and b.
start :: View
start = viewAt 3 "w1" [window "w1" [terminal "a", terminal "b"]]

atRevision :: Int -> View -> View
atRevision revision v = viewAt revision "w1" v.windows

changed :: Int -> Event
changed = SessionEvent sid . ViewChanged

effects :: Step -> [Effect]
effects = \case
    Step _ es -> es
    other -> error (show other)

next :: Step -> Session
next = \case
    Step s _ -> s
    other -> error (show other)

spec :: Spec
spec = do
    let entry n label = SessionEntry { sessionId = SessionId n, label }
        sessions = [entry "session:1" "main", entry "session:2" "work", entry "session:3" "work"]

    describe "choosing a session" $ do
        it "takes the first listed when none is asked for" $
            chooseSession Nothing sessions `shouldBe` Right (entry "session:1" "main")

        it "takes the first with the label asked for" $
            chooseSession (Just "work") sessions `shouldBe` Right (entry "session:2" "work")

        it "takes one by its id" $
            chooseSession (Just "session:3") sessions `shouldBe` Right (entry "session:3" "work")

        it "refuses a session that is not there, and a server with none" $ do
            chooseSession (Just "play") sessions `shouldBe` Left "can't find session: play"
            chooseSession Nothing [] `shouldSatisfy` isLeft

    describe "attaching" $ do
        it "mirrors the terminals the active window draws, in layout order" $ do
            let tunnel = Block { blockId = BlockId "t", creatorName = Just "com.superlogical.tunnel" }
                v = viewAt 3 "w2"
                    [ window "w1" [terminal "x"]
                    , window "w2" [terminal "a", tunnel, terminal "b"] ]
            fmap snd (attached sid 0 v)
                `shouldBe` Right [OpenStream (BlockId "a"), OpenStream (BlockId "b")]

        it "mirrors only the zoomed pane of a zoomed window" $
            fmap snd (attached sid 0 (viewAt 3 "w1"
                    [(window "w1" [terminal "a", terminal "b"]) { zoomedBlock = Just (BlockId "b") }]))
                `shouldBe` Right [OpenStream (BlockId "b")]

        it "refuses a session with no window to show" $ do
            fmap snd (attached sid 0 start { activeWindow = Nothing, windows = [] })
                `shouldBe` Left "the session has no windows"
            fmap snd (attached sid 0 (viewAt 3 "w9" [window "w1" [terminal "a"]]))
                `shouldSatisfy` isLeft

    describe "a change of the view" $ do
        it "is fetched when its revision is newer than the view held" $
            effects (applyEvent 11 (changed 4) (follow start)) `shouldBe` [FetchView]

        it "is not fetched for an event the view already takes into account" $ do
            effects (applyEvent 10 (changed 4) (follow start)) `shouldBe` []
            effects (applyEvent 11 (changed 3) (follow start)) `shouldBe` []

        it "is not fetched for another session's event" $
            effects (applyEvent 11 (SessionEvent (SessionId "session:2") (ViewChanged 9)) (follow start))
                `shouldBe` []

        it "is fetched once however many events tell of it" $ do
            let s1 = next (applyEvent 11 (changed 4) (follow start))
            effects (applyEvent 12 (changed 5) s1) `shouldBe` []

        it "is fetched again when the view that came is older than one told of" $ do
            let s1 = next (applyEvent 11 (changed 5) (follow start))
                -- Revisions can be told of out of order.
                s2 = next (applyEvent 12 (changed 4) s1)
            effects (applyView 11 (atRevision 4 start) s2) `shouldBe` [FetchView]
            effects (applyView 12 (atRevision 5 start) s2) `shouldBe` []

        it "leaves a view older than the one held untaken" $ do
            let s1 = next (applyEvent 11 (changed 4) (follow start))
                old = viewAt 2 "w1" [window "w1" [terminal "a"]]
            heldView (next (applyView 11 old s1)) `shouldBe` start

    describe "a new view" $ do
        let fetched v = applyView 12 v (next (applyEvent 11 (changed 4) (follow start)))

        it "opens the streams of panes that came and closes those of panes that went" $
            effects (fetched (viewAt 4 "w1" [window "w1" [terminal "b", terminal "c"]]))
                `shouldBe` [CloseStream (BlockId "a"), OpenStream (BlockId "c")]

        it "follows the active window to another window's panes" $
            effects (fetched (viewAt 4 "w2"
                    [window "w1" [terminal "a", terminal "b"], window "w2" [terminal "c"]]))
                `shouldBe`
                    [CloseStream (BlockId "a"), CloseStream (BlockId "b"), OpenStream (BlockId "c")]

        it "changes no stream for a change of focus alone" $
            effects (fetched (atRevision 4 start)
                    { windows = [(window "w1" [terminal "a", terminal "b"])
                        { focusedBlock = Just (BlockId "a") }] })
                `shouldBe` []

        it "ends the session when no window is left" $
            fetched (atRevision 4 start) { activeWindow = Nothing, windows = [] }
                `shouldBe` SessionOver

        it "cannot be followed when its active window is not among its windows" $
            fetched (viewAt 4 "w9" [window "w1" [terminal "a"]])
                `shouldBe` SessionBroken "the session's active window is not in its view"

        it "opens one stream for a block two shown layers place" $
            effects (fetched (viewAt 4 "w1"
                    [ let w = window "w1" [terminal "a", terminal "b", terminal "c"]
                      in w { layers = w.layers <> w.layers } ]))
                `shouldBe` [OpenStream (BlockId "c")]

    describe "a dropped event" $ do
        let dropped = EventDropped . Just

        it "has the view fetched, whatever its revision" $
            effects (applyEvent 11 (dropped sid) (follow start)) `shouldBe` [FetchView]

        it "is nothing when about another session, the whole server, or already taken into account" $ do
            effects (applyEvent 11 (dropped (SessionId "session:2")) (follow start)) `shouldBe` []
            effects (applyEvent 11 (EventDropped Nothing) (follow start)) `shouldBe` []
            effects (applyEvent 10 (dropped sid) (follow start)) `shouldBe` []

        it "has the view fetched again when the fetch under way began before it" $ do
            let s1 = next (applyEvent 11 (changed 4) (follow start))
                s2 = next (applyEvent 12 (dropped sid) s1)
            effects (applyView 11 (atRevision 4 start) s2) `shouldBe` [FetchView]
            effects (applyView 12 (atRevision 4 start) s2) `shouldBe` []

    describe "a terminal's title" $ do
        let titled = next (applyEvent 11 (SessionEvent sid (TitleChanged (BlockId "a") "vi")) (follow start))

        it "is kept as the last one told of" $
            paneTitles titled `shouldBe` Map.fromList [(BlockId "a", "vi")]

        it "is kept when it came before the view that first holds its block" $ do
            let early = next (applyEvent 11 (SessionEvent sid (TitleChanged (BlockId "c") "top")) (follow start))
                s1 = next (applyEvent 12 (changed 4) early)
                with = viewAt 4 "w1" [window "w1" [terminal "a", terminal "b", terminal "c"]]
            paneTitles (next (applyView 12 with s1)) `shouldBe` Map.fromList [(BlockId "c", "top")]

        it "is forgotten once its block has left the session" $ do
            let s1 = next (applyEvent 12 (changed 4) titled)
            paneTitles (next (applyView 12 (viewAt 4 "w1" [window "w1" [terminal "b"]]) s1))
                `shouldBe` Map.empty

    describe "the end of a session" $ do
        it "comes with its destruction, not another session's" $ do
            applyEvent 11 (SessionDestroyed sid) (follow start) `shouldBe` SessionOver
            effects (applyEvent 11 (SessionDestroyed (SessionId "session:2")) (follow start))
                `shouldBe` []

    describe "the end of a pane's stream" $ do
        it "is the pane's end for a closed block or a finished stream" $ do
            streamEnd Close { code = 4000, reason = "block closed" } `shouldBe` PaneGone
            streamEnd Close { code = 1000, reason = "" } `shouldBe` PaneGone

        it "leaves a new stream to be asked for when the server says to reconnect" $ do
            streamEnd Close { code = 1013, reason = "data reconnect required" } `shouldBe` StreamStale
            streamEnd Close { code = 1001, reason = "keepalive timeout" } `shouldBe` StreamStale

        it "is a failure with the server's reason for any other close" $ do
            streamEnd Close { code = 1011, reason = "data provider failed" }
                `shouldBe` StreamBroken "the pane's stream closed: data provider failed (status 1011)"
            streamEnd Close { code = 1001, reason = "data provider canceled" }
                `shouldBe` StreamBroken "the pane's stream closed: data provider canceled (status 1001)"
            streamEnd Close { code = 1013, reason = "data handshake rejected" }
                `shouldBe` StreamBroken "the pane's stream closed: data handshake rejected (status 1013)"
            streamEnd Close { code = 1008, reason = "data provider unavailable" }
                `shouldBe` StreamBroken "the pane's stream closed: data provider unavailable (status 1008)"
