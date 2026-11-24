-- | Reading the recorded Rex scenarios under @test\/fixtures\/rex@: one
-- directory each, never edited. A new revision or scenario appends a
-- directory.
module Hat.Rex.Corpus
    ( Direction (..)
    , transcript
    , RecordedStream (..)
    , StreamStep (..)
    , recordedStreams
    , formats
    , chunked
    , screenLines
    ) where

import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseEither, withObject, (.:), (.:?))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import Data.IORef
import Data.List (dropWhileEnd, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word16)
import System.Directory (listDirectory)
import System.FilePath (stripExtension, (</>))
import Text.Read (readMaybe)

import Hat.Geometry (Size (..))
import Hat.Rex.Data (Nonce (..))
import Hat.Rex.View (BlockId (..))
import Hat.Term.Emulator (Emulator, Screen (..), screenRowText, snapshot)

-- | Which way a transcript line went.
data Direction = ClientToServer | ServerToClient
    deriving (Eq, Show)

scenario :: FilePath -> FilePath
scenario name = "test/fixtures/rex" </> name

-- | A scenario's control transcript: one message per line.
transcript :: FilePath -> IO [(Direction, Value)]
transcript name = do
    raw <- B.readFile (scenario name </> "control.jsonl")
    either fail pure (mapM line (B8.lines raw))
  where
    line l = Aeson.eitherDecodeStrict l >>= parseEither (withObject "line" $ \o -> do
        dir <- o .: "dir" >>= \case
            ("c2s" :: Text) -> pure ClientToServer
            "s2c" -> pure ServerToClient
            other -> fail ("direction " <> show other)
        msg <- o .: "msg"
        pure (dir, msg))

-- | One data connection as an attach recorded it (@HAT_REX_LOG@).
data RecordedStream = RecordedStream
    { number :: Int  -- ^ of the @data.connect@ request that opened it
    , block :: BlockId
    , nonce :: Nonce
    , steps :: [StreamStep]  -- ^ what the server sent after its WELCOME
    }
    deriving (Eq, Show)

data StreamStep
    = Sent ByteString  -- ^ one binary message
    | Closed Word16 Text
    | Dropped          -- ^ the connection ended with no close
    deriving (Eq, Show)

-- | A scenario's data connections, in the order they were asked for.
recordedStreams :: FilePath -> IO [RecordedStream]
recordedStreams name = do
    files <- listDirectory (scenario name)
    let numbers = mapMaybe (\f -> stripPrefixStr "stream-" f >>= stripExtension "jsonl" >>= readMaybe) files
    mapM one (sort numbers)
  where
    stripPrefixStr p s = if take (length p) s == p then Just (drop (length p) s) else Nothing
    one :: Int -> IO RecordedStream
    one n = do
        let base = scenario name </> ("stream-" <> show n)
        bytes <- B.readFile (base <> ".bin")
        events <- B8.lines <$> B.readFile (base <> ".jsonl")
        either (\e -> fail (base <> ": " <> e)) pure $ case events of
            [] -> Left "no WELCOME recorded"
            opened : rest -> do
                (block, nonce) <- Aeson.eitherDecodeStrict opened >>= parseEither
                    (withObject "opened" (\o -> (,) <$> o .: "block_id" <*> (Nonce <$> o .: "nonce")))
                kinds <- mapM (\l -> Aeson.eitherDecodeStrict l >>= parseEither step) rest
                pure RecordedStream { number = n, block, nonce, steps = cut bytes kinds }
    step :: Value -> Parser (Either Int StreamStep)
    step = withObject "stream event" $ \o -> do
        bin <- o .:? "bin"
        closed <- o .:? "close"
        case (bin, closed) of
            (Just len, _) -> pure (Left len)
            (_, Just code) -> Right . Closed code <$> o .: "reason"
            _ -> pure (Right Dropped)
    cut bytes = \case
        Left len : rest -> Sent (B.take len bytes) : cut (B.drop len bytes) rest
        Right other : rest -> other : cut bytes rest
        [] -> []

-- | Rex's own text rendering of each terminal still open at a scenario's
-- end, by block.
formats :: FilePath -> IO (Map BlockId Text)
formats name = B.readFile (scenario name </> "format.json")
    >>= either fail (pure . Map.mapKeys BlockId) . Aeson.eitherDecodeStrict

-- | An action yielding these chunks in turn, then the end of the stream.
chunked :: [ByteString] -> IO (IO ByteString)
chunked chunks = do
    left <- newIORef chunks
    pure $ atomicModifyIORef' left $ \case
        c : rest -> (rest, c)
        [] -> ([], B.empty)

-- | The screen as lines without trailing blanks, like Rex's
-- @terminal.format@.
screenLines :: Emulator -> IO [Text]
screenLines e = do
    scr <- snapshot e
    pure (dropWhileEnd T.null [ T.stripEnd (screenRowText scr r) | r <- [0 .. fromIntegral scr.size.rows - 1] ])
