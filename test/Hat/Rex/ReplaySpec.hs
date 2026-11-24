module Hat.Rex.ReplaySpec (spec) where

import Control.Concurrent (yield)
import Control.Concurrent.Async (async, cancel)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM_, replicateM_)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseEither, withObject, (.:))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.IORef
import Data.List (dropWhileEnd)
import Data.Text (Text)
import Data.Text qualified as T
import System.Timeout (timeout)
import Test.Hspec

import Hat.Geometry (Size (..))
import Hat.Rex.Data (Nonce (..))
import Hat.Rex.Mirror (mirrorChunk)
import Hat.Rex.Stream (noCarry)
import Hat.Term.Emulator

-- | An action yielding these chunks in turn, then the end of the stream.
chunked :: [ByteString] -> IO (IO ByteString)
chunked chunks = do
    left <- newIORef chunks
    pure $ atomicModifyIORef' left $ \case
        c : rest -> (rest, c)
        [] -> ([], B.empty)

chunksOf :: Int -> ByteString -> [ByteString]
chunksOf n bs
    | B.null bs = []
    | otherwise = let (a, b) = B.splitAt n bs in a : chunksOf n b

-- | The screen as lines without trailing blanks, like Rex's
-- @terminal.format@.
screenLines :: Emulator -> IO [Text]
screenLines e = do
    scr <- snapshot e
    pure (dropWhileEnd T.null [ T.stripEnd (screenRowText scr r) | r <- [0 .. fromIntegral scr.size.rows - 1] ])

-- | Mirror a whole stream: the snapshot, then every chunk in order.
mirror :: Nonce -> [ByteString] -> IO (Either Text Emulator)
mirror nonce chunks = do
    next <- chunked chunks
    fromSnapshot 2000 next >>= \case
        Left e -> pure (Left e)
        Right (emu, leftover) -> do
            let follow carry bs = mirrorChunk nonce emu carry bs >>= \case
                    Left e -> pure (Left e)
                    Right (carry', _) -> next >>= \c ->
                        if B.null c then pure (Right emu) else follow carry' c
            follow noCarry leftover

spec :: Spec
spec = describe "Rex stream replay (revision 19 capture)" $ do
    let fixture name = B.readFile ("test/fixtures/rex/r19/" <> name)
        nonce = Nonce 4554578536633190305
        -- Where the snapshot ends and where the server cut its messages
        -- (stream_meta.json).
        snapshotLen = 1159
        frames bs = [B.take 1276 bs, B.drop 1276 bs]

    it "shows what Rex itself says the terminal shows" $ do
        stream <- fixture "stream.bin"
        content <- either fail pure . (>>= parseEither (withObject "format" (.: "content")))
            . Aeson.eitherDecodeStrict =<< fixture "format.json"
        Right emu <- mirror nonce (frames stream)
        screenLines emu `shouldReturn` map T.stripEnd (T.lines content)
        (.size) <$> snapshot emu `shouldReturn` Size { rows = 24, cols = 80 }

    it "hands back exactly the bytes after the snapshot" $ do
        stream <- fixture "stream.bin"
        forM_ [frames stream, [stream], chunksOf 97 stream] $ \chunks -> do
            next <- chunked chunks
            Right (_, leftover) <- fromSnapshot 2000 next
            rest <- drain next
            (leftover <> rest) `shouldBe` B.drop snapshotLen stream

    it "refuses a stream that ends inside the snapshot" $ do
        stream <- fixture "stream.bin"
        next <- chunked [B.take 500 stream]
        (fmap (const ()) <$> fromSnapshot 2000 next)
            `shouldReturn` Left "the terminal stream ended inside its snapshot"

    it "can be abandoned while it waits for more of the snapshot" $ do
        stream <- fixture "stream.bin"
        forM_ [1, 100, 500, 1100] $ \n -> do
            asked <- newEmptyMVar
            never <- newEmptyMVar
            next <- chunked [B.take n stream]
            -- The stream stalls after its first bytes.
            let stalling = next >>= \c ->
                    if B.null c then putMVar asked () >> takeMVar never else pure c
            reading <- async (fromSnapshot 2000 stalling)
            takeMVar asked
            timeout 5_000_000 (cancel reading) `shouldReturn` Just ()

    it "can be abandoned at any moment from its start" $ do
        never <- newEmptyMVar
        -- Each cancel lands a little later in the decode's setup than the
        -- one before, until one finds it waiting for the stream.
        r <- timeout 5_000_000 $ forM_ [0 .. 1000 :: Int] $ \i -> do
            started <- newEmptyMVar
            reading <- async (putMVar started () >> fromSnapshot 2000 (takeMVar never))
            takeMVar started
            replicateM_ (i `mod` 100) yield
            cancel reading
        r `shouldBe` Just ()

    it "refuses bytes that are no snapshot" $ do
        next <- chunked [B.replicate 4096 0x41]
        r <- fromSnapshot 2000 next
        fmap (const ()) r `shouldSatisfy` isLeft

    it "stops at a Rex message it cannot read, having applied what came before" $ do
        stream <- fixture "stream.bin"
        Right emu <- mirror nonce (frames stream)
        r <- mirrorChunk nonce emu noCarry
            "seen\ESC_rex1;4554578536633190305;{\"type\":\"resize\"}\ESC\\unseen"
        fmap (const ()) r `shouldSatisfy` isLeft
        last <$> screenLines emu `shouldReturn` "$ seen"

    it "starts a snapshot-born terminal with no title and nothing to answer" $ do
        stream <- fixture "stream.bin"
        Right emu <- mirror nonce (frames stream)
        -- A cursor report request and an APC, which feed would act on.
        feedMirror emu "\ESC[6n\ESC_rex1;1;{}\ESC\\"
        title emu `shouldReturn` ""
        feed emu "" `shouldReturn` []
  where
    drain next = do
        c <- next
        if B.null c then pure B.empty else (c <>) <$> drain next
