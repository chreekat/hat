module Hat.Rex.ScenarioSpec (spec) where

import Control.Monad (forM, forM_)
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseMaybe, withObject, (.:), (.:?))
import Data.ByteString.Lazy qualified as BL
import Data.List (isSuffixOf, mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Hat.Geometry (Size (..))
import Hat.Rex.Control
import Hat.Rex.Corpus
import Hat.Rex.Mirror
import Hat.Rex.Session
import Hat.Rex.Stream
import Hat.Rex.View
import Hat.Term.Cell (Color (..))
import Hat.Term.Emulator (Emulator, fromSnapshot)

-- | A request of the recorded client's, as far as a session calls for it.
data Asked = AskedView | AskedStream BlockId
    deriving (Eq, Show)

-- | The requests the recorded client made once attached, by id.
requests :: [(Direction, Value)] -> [(Text, (Text, Maybe BlockId))]
requests msgs = mapMaybe (parseMaybe (withObject "request" $ \o -> do
        rid <- o .: "id"
        method <- o .: "method"
        block <- o .:? "payload" >>= maybe (pure Nothing) (.:? "block_id")
        pure (rid, (method, block))))
    [ v | (ClientToServer, v) <- msgs ]

-- | Follow a transcript as its client did: the session at its end, and
-- the requests it called for on the way.
followed :: [(Direction, Value)] -> Either Text (Session, [Asked])
followed msgs = go Nothing [] [] [ m | (ServerToClient, v) <- msgs, Right m <- [decode v] ]
  where
    decode = decodeServerMessage . BL.toStrict . Aeson.encode
    sent = requests msgs
    methodOf rid = fst <$> lookup rid sent
    sid = case [ s | (ClientToServer, v) <- msgs
               , Just s <- [parseMaybe (withObject "attach" $ \o -> do
                    "session.attach" <- o .: "method" :: Parser Text
                    o .: "payload" >>= (.: "session_id")) v] ] of
        s : _ -> s
        [] -> SessionId ""
    asked effects = concatMap (\case
        FetchView -> [AskedView]
        OpenStream b -> [AskedStream b]
        ListSessions -> []
        CloseStream _ -> []
        ExpectAnswer _ _ -> []) effects
    go Nothing held acc = \case
        [] -> Left "the transcript holds no attach"
        EventMessage at ev : rest -> go Nothing ((at, ev) : held) acc rest
        ResponseMessage r : rest | methodOf r.id == Just "session.attach" -> do
            (s, effects) <- r.result >>= decodeAttach >>= attached sid r.seq
            -- The events that came before the attach's answer are taken after it.
            go (Just s) [] (acc <> asked effects)
                (map (uncurry EventMessage) (reverse held) <> rest)
        _ : rest -> go Nothing held acc rest
    go (Just s) held acc = \case
        [] -> Right (s, acc)
        EventMessage at ev : rest -> step (applyEvent at ev s) rest
        ResponseMessage r : rest | methodOf r.id == Just "session.view" -> do
            v <- r.result >>= decodeView
            step (applyView r.seq v s) rest
        _ : rest -> go (Just s) held acc rest
      where
        step next rest = case next of
            Step s' effects -> go (Just s') held (acc <> asked effects) rest
            _ -> Right (s, acc)

-- | Mirror a recorded stream to its end: the terminal, the pane's news,
-- and the pieces that followed the snapshot.
mirrored :: RecordedStream -> IO (Either Text (Emulator, [PaneNews], [Piece]))
mirrored s = do
    next <- chunked [ bytes | Sent bytes <- s.steps ]
    fromSnapshot 2000 next >>= \case
        Left e -> pure (Left e)
        Right (emu, leftover) -> do
            rest <- drain next
            let chunks = leftover : rest
                pieces = concat (snd (mapAccumL (splitRex s.nonce) noCarry chunks))
                follow carry news = \case
                    [] -> pure (Right (emu, news, pieces))
                    c : cs -> mirrorChunk s.nonce emu carry c >>= \case
                        Left e -> pure (Left e)
                        Right (carry', more) -> follow carry' (news <> more) cs
            follow noCarry [] chunks
  where
    drain next = next >>= \c -> if c == mempty then pure [] else (c :) <$> drain next

spec :: Spec
spec = describe "Rex window scenario (revision 19 capture)" $ do
    let name = "r19-window"

    it "is read to its last message" $ do
        msgs <- transcript name
        let decode = decodeServerMessage . BL.toStrict . Aeson.encode
        [ (v, e) | (ServerToClient, v) <- msgs, Left e <- [decode v] ] `shouldBe` []

    it "has the session call for the very requests the recorded client made" $ do
        msgs <- transcript name
        let made = [ a | (_, (method, block)) <- requests msgs
                   , a <- case (method, block) of
                        ("session.view", _) -> [AskedView]
                        ("data.connect", Just b) -> [AskedStream b]
                        _ -> [] ]
        length made `shouldSatisfy` (> 10)
        fmap snd (followed msgs) `shouldBe` Right made

    it "ends on the first of two windows, a floating layer over its tiled one, a title known" $ do
        Right (s, _) <- followed <$> transcript name
        let view = heldView s
        map (.label) view.windows `shouldBe` ["one", "two"]
        fmap (.label) (activeWindowOf view) `shouldBe` Just "one"
        [ placed l.placement | Just w <- [activeWindowOf view], l <- w.layers ]
            `shouldBe` ["tiled", "floating"]
        Map.elems (paneTitles s) `shouldBe` ["my-title"]

    it "mirrors every stream to its end" $ do
        streams <- recordedStreams name
        length streams `shouldSatisfy` (> 5)
        forM_ streams $ \s -> do
            r <- mirrored s
            fmap (const ()) r `shouldBe` Right ()

    it "shows on each terminal's screen the end of what Rex itself says the terminal holds" $ do
        streams <- recordedStreams name
        oracle <- formats name
        Map.size oracle `shouldBe` 3
        forM_ (Map.toList oracle) $ \(bid, content) -> do
            -- The terminal's last stream ran to the scenario's end.
            let s = last [ st | st <- streams, st.block == bid ]
            Right (emu, _, _) <- mirrored s
            shown <- screenLines emu
            -- Rex's rendering begins with what has scrolled off the screen.
            shown `shouldSatisfy` (\ls -> not (null ls) && ls `isSuffixOf` map T.stripEnd (T.lines content))

    it "meets a resize in mid-stream, a theme, and a program's exit" $ do
        streams <- recordedStreams name
        seen <- forM streams $ \s -> do
            Right (_, news, pieces) <- mirrored s
            pure (news, pieces)
        let resizes pieces = [ sz | RexMessage (Resize sz) <- dropWhile (not . isBytes) pieces ]
            isBytes = \case
                TermBytes _ -> True
                _ -> False
        concatMap (resizes . snd) seen `shouldBe` [Size { rows = 5, cols = 30 }]
        [ t | (news, _) <- seen, NewTheme t <- news ] `shouldSatisfy` all (== Theme
            { foreground = RGB 0xd6 0xde 0xeb, background = RGB 0x01 0x16 0x27
            , palette = Map.fromList [(1, RGB 0xef 0x53 0x50)] })
        [ t | (news, _) <- seen, NewTheme t <- news ] `shouldSatisfy` (not . null)
        [ code | (news, _) <- seen, ProgramExited code <- news ] `shouldSatisfy`
            (\codes -> not (null codes) && all (== Just 3) codes)
  where
    placed = \case
        Tiled -> "tiled" :: Text
        Floating _ -> "floating"
