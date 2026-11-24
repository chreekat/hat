module Hat.Rex.ControlSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseEither, withObject, (.:))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft)
import Data.Text (Text)
import Test.Hspec

import Hat.Rex.Control
import Hat.Rex.View

-- | Which way a transcript line went.
data Direction = ClientToServer | ServerToClient
    deriving (Eq, Show)

-- | A revision's recorded control transcript: one message per line, never
-- edited. A new revision appends a directory.
transcript :: FilePath -> IO [(Direction, Value)]
transcript revision = do
    raw <- B.readFile ("test/fixtures/rex/" <> revision <> "/control.jsonl")
    either fail pure (mapM line (B8.lines raw))
  where
    line l = Aeson.eitherDecodeStrict l >>= parseEither (withObject "line" $ \o -> do
        dir <- o .: "dir" >>= \case
            ("c2s" :: Text) -> pure ClientToServer
            "s2c" -> pure ServerToClient
            other -> fail ("direction " <> show other)
        msg <- o .: "msg"
        pure (dir, msg))

decodeValue :: Value -> Either Text ServerMessage
decodeValue = decodeServerMessage . BL.toStrict . Aeson.encode

sid :: SessionId
sid = SessionId "session:01a20ce8-6af3-7b3f-a1bf-df8bdbcacd8a"

bid :: BlockId
bid = BlockId "block:01a20ce8-6af4-76be-aecf-6211a916db8d"

wid :: WindowId
wid = WindowId "window:01a20ce8-6b00-78ef-aad9-c75ce0d97b15"

spec :: Spec
spec = describe "Rex control protocol" $ do
    describe "revision 19 transcript" $ do
        it "reads every message the server sent" $ do
            msgs <- transcript "r19"
            let unread = [ (v, e) | (ServerToClient, v) <- msgs, Left e <- [decodeValue v] ]
            unread `shouldBe` []

        it "writes the hello and the attach sequence as recorded" $ do
            sent <- map snd . filter ((== ClientToServer) . fst) <$> transcript "r19"
            [ hello "linux"
              , request 1 sessionList
              , request 2 (sessionAttach sid)
              , request 3 (dataConnect sid bid)
              ] `shouldBe` take 4 sent

        it "reads the recorded results" $ do
            msgs <- transcript "r19"
            let results = [ r | (ServerToClient, v) <- msgs
                          , Right (ResponseMessage r) <- [decodeValue v] ]
                payload n = case [ p | r <- results, r.id == n, Right p <- [r.result] ] of
                    p : _ -> pure p
                    [] -> fail ("no result for request " <> show n)
            (decodeSessionList <$> payload "1")
                `shouldReturn` Right [SessionEntry { sessionId = sid, label = "main" }]
            (decodeAttach <$> payload "2") `shouldReturn` Right View
                { revision = 1
                , label = "main"
                , activeWindow = Just wid
                , windows =
                    [ Window
                        { windowId = wid
                        , label = "main"
                        , focusedBlock = Just bid
                        , zoomedBlock = Nothing
                        , layers =
                            [ Layer
                                { placement = Tiled
                                , presentation = Shown
                                , layout = Just (Pane bid)
                                , blocks = [Block { blockId = bid, creatorName = Just "com.superlogical.terminal" }]
                                } ]
                        } ]
                }
            (decodeTicket <$> payload "3") `shouldReturn` Right "<redacted>"

        it "reads the events hat acts on, each with its place" $ do
            msgs <- transcript "r19"
            let events = [ (n, e) | (ServerToClient, v) <- msgs
                         , Right (EventMessage n e) <- [decodeValue v] ]
            map fst events `shouldBe` [1 .. 6]
            filter (known . snd) events `shouldBe`
                [ (5, SessionEvent sid (ViewChanged 2)), (6, SessionDestroyed sid) ]

        it "reads the view session.view gives as the one the attach gave" $ do
            msgs <- transcript "r19"
            let payload n = [ p | (ServerToClient, v) <- msgs
                            , Right (ResponseMessage r) <- [decodeValue v], r.id == n
                            , Right p <- [r.result] ]
            map decodeView (payload "6") `shouldBe` map decodeAttach (payload "2")

        it "writes a view request as recorded" $ do
            sent <- map snd . filter ((== ClientToServer) . fst) <$> transcript "r19"
            request 6 (sessionView sid) `shouldBe` sent !! 6

    describe "welcome" $ do
        let welcome rev = Welcome { protocol = "rex.control.v1", revision = rev }

        it "accepts the revision hat asked for" $
            checkWelcome (welcome 19) `shouldBe` Right ()

        it "refuses a revision outside hat's range" $ do
            checkWelcome (welcome 18) `shouldSatisfy` isLeft
            checkWelcome (welcome 20) `shouldSatisfy` isLeft

        it "takes a welcome naming no revision as revision 0" $
            decodeServerMessage "{\"type\":\"welcome\",\"protocol\":\"rex.control.v1\",\"limits\":{}}"
                `shouldBe` Right (WelcomeMessage (welcome 0))

        it "refuses another protocol" $
            checkWelcome Welcome { protocol = "rex.control.v2", revision = 19 }
                `shouldSatisfy` isLeft

    describe "tolerance" $ do
        it "carries a message type it does not know" $
            decodeServerMessage "{\"type\":\"notice\",\"text\":\"hi\"}"
                `shouldBe` Right (UnknownMessage "notice")

        it "carries events it does not know, in or out of a session" $ do
            decodeValue (event "hosts_changed" (object []))
                `shouldBe` Right (EventMessage 7 (UnknownEvent "hosts_changed"))
            decodeValue (event "session_event" (object
                    [ "session_id" .= sid
                    , "event" .= object ["type" .= ("window_created" :: Text), "payload" .= object []] ]))
                `shouldBe` Right (EventMessage 7 (SessionEvent sid (UnknownSessionEvent "window_created")))

        it "ignores fields it does not know" $
            decodeValue (object
                    [ "type" .= ("event" :: Text), "seq" .= (7 :: Int), "later" .= True
                    , "payload" .= object
                        [ "type" .= ("session_destroyed" :: Text)
                        , "payload" .= object ["session_id" .= sid, "why" .= ("x" :: Text)] ] ])
                `shouldBe` Right (EventMessage 7 (SessionDestroyed sid))

        it "reads a terminal's title change, and no other block event" $ do
            let blockEvent creator name fields = event "session_event" (object
                    [ "session_id" .= sid
                    , "event" .= object
                        [ "type" .= ("block_event" :: Text)
                        , "payload" .= object
                            [ "block_id" .= bid, "creator_name" .= (creator :: Text)
                            , "name" .= (name :: Text), "payload" .= fields ] ] ])
            decodeValue (blockEvent "com.superlogical.terminal" "title_changed"
                    (object ["title" .= ("vi" :: Text), "owner" .= Aeson.Null]))
                `shouldBe` Right (EventMessage 7 (SessionEvent sid (TitleChanged bid "vi")))
            decodeValue (blockEvent "com.superlogical.terminal" "bell" (object []))
                `shouldBe` Right (EventMessage 7 (SessionEvent sid (UnknownSessionEvent "block_event")))
            decodeValue (blockEvent "com.example.other" "title_changed" (object []))
                `shouldBe` Right (EventMessage 7 (SessionEvent sid (UnknownSessionEvent "block_event")))

        it "reads a dropped event, with the session it was about" $ do
            decodeValue (event "event_dropped" (object
                    ["event_type" .= ("block_event" :: Text), "session_id" .= sid]))
                `shouldBe` Right (EventMessage 7 (EventDropped (Just sid)))
            decodeValue (event "event_dropped" (object ["event_type" .= ("hosts_changed" :: Text)]))
                `shouldBe` Right (EventMessage 7 (EventDropped Nothing))

        it "reads a failed request's message, whatever its code" $
            decodeValue (object
                    [ "type" .= ("response" :: Text), "id" .= ("2" :: Text), "seq" .= (0 :: Int)
                    , "error" .= object
                        [ "code" .= ("from_the_future" :: Text), "message" .= ("no" :: Text)
                        , "status" .= (404 :: Int) ] ])
                `shouldBe` Right (ResponseMessage Response { id = "2", seq = 0, result = Left "no" })

        it "needs only the fields hat acts on" $ do
            decodeValue (object
                    [ "type" .= ("response" :: Text), "id" .= ("2" :: Text)
                    , "error" .= object ["message" .= ("no" :: Text)] ])
                `shouldBe` Right (ResponseMessage Response { id = "2", seq = 0, result = Left "no" })
            decodeValue (object
                    [ "type" .= ("event" :: Text), "seq" .= (3 :: Int)
                    , "payload" .= object
                        [ "type" .= ("session_destroyed" :: Text)
                        , "payload" .= object ["session_id" .= sid] ] ])
                `shouldBe` Right (EventMessage 3 (SessionDestroyed sid))

        it "refuses an event that does not say its place" $
            decodeValue (object
                    [ "type" .= ("event" :: Text)
                    , "payload" .= object
                        [ "type" .= ("session_destroyed" :: Text)
                        , "payload" .= object ["session_id" .= sid] ] ])
                `shouldSatisfy` isLeft

        it "takes absent or null lists as empty and an absent label as none" $ do
            let bare layers = View
                    { revision = 3, label = "", activeWindow = Nothing
                    , windows = [Window
                        { windowId = wid, label = "", focusedBlock = Nothing
                        , zoomedBlock = Nothing, layers }] }
                viewOf fields = decodeAttach (object ["view" .= object (("revision" .= (3 :: Int)) : fields)])
            decodeSessionList (object []) `shouldBe` Right []
            decodeSessionList (object ["sessions" .= Aeson.Null]) `shouldBe` Right []
            decodeSessionList (object ["sessions" .= [object ["session_id" .= sid]]])
                `shouldBe` Right [SessionEntry { sessionId = sid, label = "" }]
            viewOf ["windows" .= [object ["window_id" .= wid]]] `shouldBe` Right (bare [])
            viewOf ["windows" .= [object
                    [ "window_id" .= wid
                    , "layers" .= [object
                        [ "kind" .= ("tiled" :: Text), "layout" .= Aeson.Null
                        , "blocks" .= Aeson.Null ]] ]]]
                `shouldBe` Right (bare
                    [Layer { placement = Tiled, presentation = Shown, layout = Nothing, blocks = [] }])
            viewOf [] `shouldBe` Right View
                { revision = 3, label = "", activeWindow = Nothing, windows = [] }

        it "draws what it does not know as the protocol says to" $ do
            let layerOf fields = decodeAttach (object ["view" .= object
                    [ "revision" .= (1 :: Int)
                    , "windows" .= [object ["window_id" .= wid, "layers" .= [object fields]]] ]])
                    >>= \v -> case v.windows of
                        [Window { layers = [l] }] -> Right l
                        _ -> Left "not one layer"
                split dir = object
                    [ "split" .= object
                        [ "direction" .= (dir :: Text), "ratio" .= (0.25 :: Double)
                        , "before" .= object ["block_id" .= bid]
                        , "after" .= object ["block_id" .= bid] ] ]
            -- A layer kind from a newer server floats; a state is shown.
            layerOf [ "kind" .= ("docked" :: Text), "bounds" .= [0.5, 0, 0.5, 1 :: Double]
                    , "state" .= ("shaded" :: Text), "layout" .= split "diagonal" ]
                `shouldBe` Right Layer
                    { placement = Floating Bounds { x = 0.5, y = 0, w = 0.5, h = 1 }
                    , presentation = Shown
                    , layout = Just (Split Horizontal 0.25 (Pane bid) (Pane bid))
                    , blocks = [] }
            (fmap (.presentation) (layerOf
                    [ "kind" .= ("floating" :: Text), "bounds" .= [0, 0, 1, 1 :: Double]
                    , "state" .= ("minimized" :: Text) ]))
                `shouldBe` Right Minimized
            (fmap (.layout) (layerOf ["kind" .= ("tiled" :: Text), "layout" .= split "vertical"]))
                `shouldBe` Right (Just (Split Vertical 0.25 (Pane bid) (Pane bid)))

        it "refuses a known event missing the field hat acts on" $
            decodeValue (event "session_destroyed" (object [])) `shouldSatisfy` isLeft

        it "refuses a message with no type" $
            decodeServerMessage "{\"seq\":1}" `shouldSatisfy` isLeft
  where
    event :: Text -> Value -> Value
    event name fields = object
        [ "type" .= ("event" :: Text), "seq" .= (7 :: Int)
        , "payload" .= object ["type" .= name, "payload" .= fields] ]
    known = \case
        UnknownEvent _ -> False
        SessionEvent _ (UnknownSessionEvent _) -> False
        _ -> True
