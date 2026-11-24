-- | Following a Rex terminal stream with a local emulator.
module Hat.Rex.Mirror
    ( PaneNews (..)
    , mirrorChunk
    ) where

import Data.ByteString (ByteString)
import Data.Text (Text)

import Hat.Rex.Data (Nonce)
import Hat.Rex.Stream
import Hat.Term.Emulator (Emulator, feedMirror, resize)

-- | What a stream says of its pane beyond what the emulator holds.
data PaneNews
    = NewTheme Theme
    | ProgramExited (Maybe Int)  -- ^ with its exit code, where it left one
    deriving (Eq, Show)

-- | Apply the next chunk of a pane's stream, after its snapshot, to the
-- pane's emulator: the program's bytes are fed and Rex's resizes acted
-- on, each in its place. Gives the carry for the chunk after and the
-- pane's news in stream order, or why the stream cannot be followed
-- further.
mirrorChunk :: Nonce -> Emulator -> Carry -> ByteString -> IO (Either Text (Carry, [PaneNews]))
mirrorChunk nonce emu carry chunk = go [] pieces
  where
    (carry', pieces) = splitRex nonce carry chunk
    go news = \case
        [] -> pure (Right (carry', reverse news))
        TermBytes bs : rest -> feedMirror emu bs >> go news rest
        RexMessage (Resize sz) : rest -> resize emu sz >> go news rest
        RexMessage (ThemeSet theme) : rest -> go (NewTheme theme : news) rest
        RexMessage (ChildExited code) : rest -> go (ProgramExited code : news) rest
        RexMessage (UnknownStreamMessage _) : rest -> go news rest
        StreamError why : _ -> pure (Left why)
