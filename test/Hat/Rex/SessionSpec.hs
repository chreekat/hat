module Hat.Rex.SessionSpec (spec) where

import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Set qualified as Set
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck hiding (label)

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

-- | What a step calls for, the deadlines it sets aside.
effects :: Step -> [Effect]
effects = \case
    Step _ es -> filter (\case
        ExpectAnswer {} -> False
        _ -> True) es
    other -> error (show other)

next :: Step -> Session
next = \case
    Step s _ -> s
    other -> error (show other)

-- | Something a server tells a client of the session, in the order told.
data Told
    = Changed [Text]   -- ^ the window's panes are now these
    | Titled Text Text -- ^ a block's terminal has this title
    | Closed Text      -- ^ a block the window does not show has closed
    | Lost             -- ^ an event about the session was too large to send
    deriving (Show)

-- | What a server tells, and for each time the client fetches the view,
-- in turn: how many more of the server's events reach the client before
-- the answer does, and how many of those the answer already takes into
-- account. An answer never comes before an event it takes into account,
-- as on the one connection both travel. A block that has closed is not
-- heard of again.
data Play = Play [Told] [(Int, Int)]
    deriving (Show)

-- | Whether no block is heard of after it closed, or closes while shown.
possible :: [Told] -> Bool
possible = go ["a", "b"] []
  where
    go shown gone = \case
        [] -> True
        Changed bs : rest -> not (any (`elem` gone) bs) && go bs gone rest
        Titled b _ : rest -> b `notElem` gone && go shown gone rest
        Closed b : rest -> b `notElem` shown && b `notElem` gone && go shown (b : gone) rest
        Lost : rest -> go shown gone rest

instance Arbitrary Play where
    arbitrary = Play
        <$> sized (\n -> choose (0, n) >>= telling ["a", "b"] ["a", "b"] (0 :: Int))
        <*> listOf ((,) <$> choose (0, 4) <*> choose (0, 4))
      where
        -- Tell so many things more, of the blocks shown and those there are.
        telling _ _ _ 0 = pure []
        telling shown live made n = frequency $
            [ (4, do
                let new = "n" <> T.pack (show made)
                bs <- take <$> choose (1, 4) <*> shuffle (new : live)
                (Changed bs :) <$> telling bs (if new `elem` bs then new : live else live) (made + 1) (n - 1))
            , (2, do
                t <- Titled <$> elements live <*> elements ["sh", "vi", "top"]
                (t :) <$> telling shown live made (n - 1))
            , (1, (Lost :) <$> telling shown live made (n - 1)) ]
            <> [ (2, do
                    b <- elements hidden
                    (Closed b :) <$> telling shown (filter (/= b) live) made (n - 1))
               | let hidden = filter (`notElem` shown) live, not (null hidden) ]
    shrink (Play told lags) =
        [ Play t lags | t <- shrinkList (const []) told, possible t ]
            <> [ Play told l | l <- shrinkList (\(a, b) -> [ (a', b') | (a', b') <- shrink (a, b), a' >= 0, b' >= 0 ]) lags ]

-- | How a play left a client.
data Played = Played
    { session :: Session
    , streams :: Set.Set BlockId  -- ^ the streams opened and not closed
    , faults :: [String]
        -- ^ each stream opened while open, or closed while not
    , lastView :: View  -- ^ the view the server ends on
    , lastTitles :: Map.Map BlockId Text
        -- ^ the titles the server ends on, of that view's blocks
    }

-- | Follow a play from 'start'.
played :: Play -> Played
played (Play told lags) = Played
    { session, streams, faults = reverse faults, lastView = viewAfter n, lastTitles }
  where
    (session, (streams, faults)) = case attached sid 10 start of
        Right (s, es) -> go 0 Nothing lags s (carry (Set.empty, []) es)
        Left e -> error (show e)
    n = length told
    -- The server's view once it has told the first so many things.
    viewAfter j = case [ bs | Changed bs <- take j told ] of
        [] -> start
        changes -> viewAt (3 + length changes) "w1" [window "w1" (map terminal (last changes))]
    lastTitles = Map.restrictKeys
        (Map.fromList [ (BlockId b, t) | Titled b t <- told ])
        (Set.fromList [ b.blockId | w <- (viewAfter n).windows, l <- w.layers, b <- l.blocks ])
    eventAt j = case told !! (j - 1) of
        Changed _ -> changed (viewAfter j).revision
        Titled b t -> SessionEvent sid (TitleChanged (BlockId b) t)
        Closed b -> SessionEvent sid (BlockClosed (BlockId b))
        Lost -> EventDropped (Just sid)
    -- The streams open once effects are carried out, and what was wrong
    -- in them.
    carry = foldl $ \(open, wrong) -> \case
        OpenStream b
            | b `Set.member` open -> (open, ("opened twice: " <> show b) : wrong)
            | otherwise -> (Set.insert b open, wrong)
        CloseStream b
            | b `Set.member` open -> (Set.delete b open, wrong)
            | otherwise -> (open, ("closed unopened: " <> show b) : wrong)
        _ -> (open, wrong)
    -- At the j-th of the server's events, with the answer under way (when
    -- it comes, and what it takes into account) and the lags still unused.
    go j answer ls s acc
        | Just (due, asOf) <- answer, due <= j || j >= n =
            fetching j ls (applyView (10 + asOf) (viewAfter asOf) s) acc
        | j >= n = (s, acc)
        | otherwise =
            let stepped = applyEvent (10 + j + 1) (eventAt (j + 1)) s
            in case answer of
                Just _ -> go (j + 1) answer ls (next stepped) (carry acc (effects stepped))
                Nothing -> fetching (j + 1) ls stepped acc
    -- Take a step made with no answer under way: a fetch it calls for is
    -- answered after the next lag.
    fetching j ls stepped acc
        | FetchView `elem` effects stepped =
            let (later, known) = case ls of
                    l : _ -> l
                    [] -> (0, 0)
                due = min n (j + later)
            in go j (Just (due, min due (j + known))) (drop 1 ls) (next stepped) acc'
        | otherwise = go j Nothing ls (next stepped) acc'
      where
        acc' = carry acc (effects stepped)

spec :: Spec
spec = do
    let entry n name = SessionEntry { sessionId = SessionId n, label = name }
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

    describe "a view that cannot be fetched" $ do
        let failing = next (viewFailed "session not found" (next (applyEvent 11 (changed 4) (follow start))))

        it "has the server asked which sessions it has" $
            effects (viewFailed "session not found" (follow start)) `shouldBe` [ListSessions]

        it "is the session's end when the session is no longer among them" $
            applySessions (Right [entry "session:2" "x"]) failing `shouldBe` SessionOver

        it "is an error when the session is still there, or the server will not say" $ do
            applySessions (Right [entry "session:2" "x", entry "session:1" "main"]) failing
                `shouldBe` SessionBroken "session.view: session not found"
            applySessions (Left "no") failing
                `shouldBe` SessionBroken "session.view: session not found"

        it "is the session's end when its destruction is told first" $
            applyEvent 12 (SessionDestroyed sid) failing `shouldBe` SessionOver

    describe "an answer that does not come by its deadline" $ do
        let asked = applyEvent 11 (changed 4) (follow start)
            failing = viewFailed "session not found" (next asked)

        it "is waited for from when it is asked for" $ do
            asked `shouldBe` Step (next asked) [FetchView, ExpectAnswer (AskNo 1) answerDeadline]
            failing `shouldBe` Step (next failing) [ListSessions, ExpectAnswer (AskNo 2) answerDeadline]

        it "ends the attach, saying what the server did not answer" $ do
            unanswered (AskNo 1) (next asked)
                `shouldBe` SessionBroken "the Rex server did not answer session.view within 30 s"
            unanswered (AskNo 2) (next failing)
                `shouldBe` SessionBroken "the Rex server did not answer session.list within 30 s"

        it "is nothing once the answer has come, or when a later asking is waited for" $ do
            let answered = next (applyView 11 (atRevision 4 start) (next asked))
            unanswered (AskNo 1) answered `shouldBe` Step answered []
            unanswered (AskNo 1) (next failing) `shouldBe` Step (next failing) []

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

        it "is forgotten once its block has closed" $ do
            let early = next (applyEvent 11 (SessionEvent sid (TitleChanged (BlockId "c") "top")) (follow start))
            next (applyEvent 12 (SessionEvent sid (BlockClosed (BlockId "c"))) early) `shouldBe` follow start

        it "is not among the titles once its block has left the view" $ do
            let s1 = next (applyEvent 12 (changed 4) titled)
            paneTitles (next (applyView 12 (viewAt 4 "w1" [window "w1" [terminal "b"]]) s1))
                `shouldBe` Map.empty

    describe "however the server's answers fall among its events" $
        prop "the view and titles held at the end are the server's last, the streams open its terminals'" $
            \play -> do
                let end = played play
                    shown = Set.fromList [ b.blockId | w <- end.lastView.windows, b <- shownBlocks w ]
                heldView end.session === end.lastView .&&. paneTitles end.session === end.lastTitles
                    .&&. end.faults === [] .&&. end.streams === shown

    describe "the end of a session" $ do
        it "comes with its destruction, not another session's" $ do
            applyEvent 11 (SessionDestroyed sid) (follow start) `shouldBe` SessionOver
            effects (applyEvent 11 (SessionDestroyed (SessionId "session:2")) (follow start))
                `shouldBe` []
