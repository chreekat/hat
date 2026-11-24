-- | A record of a Rex attach for debugging and for capturing test corpora,
-- in the layout of the scenario directories under @test\/fixtures\/rex@:
-- the control messages as one JSON line each, and beside each pane
-- stream's bytes one JSON line for each thing that happened on it.
module Hat.Rex.Log
    ( Direction (..)
    , controlLine
    , redact
    , StreamRecord (..)
    , streamLine
    ) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text.Encoding qualified as TE

import Hat.Rex.Conn (Close (..))
import Hat.Rex.Data (Nonce (..))
import Hat.Rex.View (BlockId)

-- | Which way a control message went.
data Direction = ClientToServer | ServerToClient
    deriving (Eq, Show)

-- | The line recording a control message, secrets redacted. A message that
-- is not JSON is recorded as the text it was.
controlLine :: Direction -> ByteString -> ByteString
controlLine dir raw = BL.toStrict . (<> "\n") . Aeson.encode $ object
    [ "dir" .= (case dir of
        ClientToServer -> "c2s"
        ServerToClient -> "s2c" :: Text)
    , "msg" .= maybe (String (TE.decodeUtf8Lenient raw)) redact (Aeson.decodeStrict raw)
    ]

-- | A message without the values that would let a reader act as this
-- client: reconnect tokens and data tickets, wherever they sit.
redact :: Value -> Value
redact = \case
    Object o -> Object (KeyMap.mapWithKey field o)
    Array a -> Array (fmap redact a)
    v -> v
  where
    field k v
        | Key.toText k `elem` ["reconnect_token", "ticket"] = String "<redacted>"
        | otherwise = redact v

-- | One thing that happened on a pane's data connection.
data StreamRecord
    = StreamOpened BlockId Nonce
        -- ^ the server's WELCOME, of which only the channel nonce is kept:
        -- it marks Rex's messages among the stream's bytes, and opens
        -- nothing
    | StreamMessage Int  -- ^ a binary message of so many stream bytes
    | StreamClosed Close
    | StreamLost         -- ^ the connection ended with no close
    deriving (Eq, Show)

-- | The line recording it.
streamLine :: StreamRecord -> ByteString
streamLine r = BL.toStrict . (<> "\n") . Aeson.encode $ case r of
    StreamOpened bid (Nonce nonce) -> object ["block_id" .= bid, "nonce" .= nonce]
    StreamMessage len -> object ["bin" .= len]
    StreamClosed c -> object ["close" .= c.code, "reason" .= c.reason]
    StreamLost -> object ["lost" .= True]
