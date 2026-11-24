-- | A Rex terminal stream after its snapshot: the program's output, with
-- Rex's own messages among it as @ESC _ rex1;\<nonce\>;\<json\> ESC \\@.
module Hat.Rex.Stream
    ( Piece (..)
    , StreamMessage (..)
    , Theme (..)
    , Carry
    , noCarry
    , splitRex
    , maxMessageBytes
    ) where

import Data.Aeson (eitherDecodeStrict, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as TR
import Data.Word (Word16, Word8)

import Hat.Geometry (Size (..))
import Hat.Rex.Data (Nonce (..))
import Hat.Term.Cell (Color (..))

-- | One stretch of a stream, in stream order.
data Piece
    = TermBytes ByteString   -- ^ for the terminal, as they are
    | RexMessage StreamMessage
    | StreamError Text       -- ^ the stream cannot be followed past here
    deriving (Eq, Show)

data StreamMessage
    = Resize Size            -- ^ the terminal's size from here on
    | ThemeSet Theme         -- ^ the terminal's default colours from here on
    | ChildExited (Maybe Int)
        -- ^ the terminal's program is gone, with its exit code where it
        -- left one; no more of its output follows
    | UnknownStreamMessage Text  -- ^ a @type@ hat does not act on
    deriving (Eq, Show)

-- | A terminal's default colours: each the built-in one unless set.
data Theme = Theme
    { foreground :: Color  -- ^ 'DefaultColor' for the built-in one
    , background :: Color
    , palette :: Map Int Color  -- ^ the palette entries that are not built in
    }
    deriving (Eq, Show)

-- | The end of a chunk that may be the start of a Rex message.
newtype Carry = Carry ByteString
    deriving (Eq, Show)

noCarry :: Carry
noCarry = Carry B.empty

-- | The most a Rex message may hold between its marker and its end.
maxMessageBytes :: Int
maxMessageBytes = 1024 * 1024

-- | Split what was carried plus a new chunk into terminal bytes and Rex
-- messages. Only the exact marker carrying the channel's nonce opens a
-- message: the nonce is a secret no program can print, and JSON holds no raw
-- ESC, so the first @ESC \\@ after the marker ends it. Any other APC,
-- @rex1@ with another nonce included, stays among the terminal bytes.
splitRex :: Nonce -> Carry -> ByteString -> (Carry, [Piece])
splitRex (Nonce nonce) (Carry carried) chunk = go (carried <> chunk)
  where
    marker = BL.toStrict . BB.toLazyByteString $
        "\ESC_rex1;" <> BB.word64Dec nonce <> ";"
    go buf = case B.breakSubstring marker buf of
        (before, rest)
            | B.null rest ->
                let held = partialMarker buf
                    out = B.dropEnd (B.length held) buf
                in (Carry held, term out)
            | otherwise ->
                let body = B.drop (B.length marker) rest
                in case B.breakSubstring "\ESC\\" body of
                    (json, end)
                        | B.length json > maxMessageBytes ->
                            (noCarry, term before <> [StreamError "a Rex stream message exceeds 1 MiB"])
                        | B.null end -> (Carry rest, term before)
                        | otherwise ->
                            (term before <>) . (message json :) <$> go (B.drop 2 end)
    term bs = [TermBytes bs | not (B.null bs)]
    -- The longest end of the buffer that begins the marker.
    partialMarker buf =
        case [ t | n <- [min (B.length marker - 1) (B.length buf), min (B.length marker - 1) (B.length buf) - 1 .. 1]
                 , let t = B.takeEnd n buf, t `B.isPrefixOf` marker ] of
            t : _ -> t
            [] -> B.empty

-- | Read a Rex message's JSON.
message :: ByteString -> Piece
message json = either (StreamError . ("unreadable Rex stream message: " <>) . T.pack) RexMessage $
    eitherDecodeStrict json >>= parseEither (withObject "stream message" $ \o ->
        (o .: "type" :: Parser Text) >>= \case
            "resize" -> do
                cols <- o .: "cols" :: Parser Word16
                rows <- o .: "rows"
                pure (Resize Size { rows, cols })
            "theme" -> do
                foreground <- o .:? "foreground" .!= "" >>= colour
                background <- o .:? "background" .!= "" >>= colour
                entries <- o .:? "palette" .!= []
                palette <- Map.fromList <$> mapM paletteEntry entries
                pure (ThemeSet Theme { foreground, background, palette })
            "child_exited" -> ChildExited <$> o .:? "exit_code"
            other -> pure (UnknownStreamMessage other))
  where
    -- @RRGGBB@ or @#RRGGBB@; empty for the built-in colour.
    colour :: Text -> Parser Color
    colour t
        | T.null t = pure DefaultColor
        | otherwise = maybe (fail ("colour " <> show t)) pure (rgb t)
    rgb :: Text -> Maybe Color
    rgb t = case TR.hexadecimal digits of
        Right (n, "") | T.length digits == 6 ->
            Just (RGB (byte (n `shiftR` 16)) (byte (n `shiftR` 8)) (byte n))
        _ -> Nothing
      where
        digits = maybe t id (T.stripPrefix "#" t)
    byte :: Int -> Word8
    byte n = fromIntegral (n .&. 0xff)
    -- @index=RRGGBB@
    paletteEntry :: Text -> Parser (Int, Color)
    paletteEntry t = case T.breakOn "=" t of
        (ix, rest) | Right (n, "") <- TR.decimal ix, n <= 255, Just c <- rgb (T.drop 1 rest) ->
            pure (n, c)
        _ -> fail ("palette entry " <> show t)
