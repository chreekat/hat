-- | A Rex session's view: its windows, their layers and layouts, and the
-- blocks in them, as @session.attach@ and @session.view@ report it.
module Hat.Rex.View
    ( SessionId (..)
    , WindowId (..)
    , BlockId (..)
    , View (..)
    , Window (..)
    , Layer (..)
    , Placement (..)
    , Bounds (..)
    , Presentation (..)
    , Layout (..)
    , SplitDirection (..)
    , Block (..)
    , parseView
    , terminalCreator
    , activeWindowOf
    , shownLayers
    , shownBlocks
    , layoutBlocks
    ) where

import Data.Aeson (FromJSON, ToJSON, Value, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

newtype SessionId = SessionId Text
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON, ToJSON)

newtype WindowId = WindowId Text
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON, ToJSON)

newtype BlockId = BlockId Text
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON, ToJSON)

data View = View
    { revision :: Int  -- ^ larger for a newer view of the same session
    , label :: Text
    , activeWindow :: Maybe WindowId  -- ^ 'Nothing' for a session with no windows
    , windows :: [Window]  -- ^ in the session's order
    }
    deriving (Eq, Show)

data Window = Window
    { windowId :: WindowId
    , label :: Text
    , focusedBlock :: Maybe BlockId
    , zoomedBlock :: Maybe BlockId  -- ^ the block drawn over the whole window
    , layers :: [Layer]  -- ^ back to front
    }
    deriving (Eq, Show)

data Layer = Layer
    { placement :: Placement
    , presentation :: Presentation
    , layout :: Maybe Layout  -- ^ 'Nothing' for a layer with no blocks
    , blocks :: [Block]
    }
    deriving (Eq, Show)

data Placement
    = Tiled            -- ^ fills the window
    | Floating Bounds  -- ^ sits over the layers behind it
    deriving (Eq, Show)

-- | A place in a window, in fractions of its width and height.
data Bounds = Bounds
    { x :: Double
    , y :: Double
    , w :: Double
    , h :: Double
    }
    deriving (Eq, Show)

data Presentation
    = Shown
    | Minimized  -- ^ not drawn; its blocks keep running
    deriving (Eq, Show)

-- | How a layer divides its space between blocks.
data Layout
    = Pane BlockId
    | Split SplitDirection Double Layout Layout
        -- ^ the fraction of the space the first side gets, then the sides
    deriving (Eq, Show)

data SplitDirection
    = Horizontal  -- ^ the first side on the left
    | Vertical    -- ^ the first side on top
    deriving (Eq, Show)

data Block = Block
    { blockId :: BlockId
    , creatorName :: Maybe Text
    }
    deriving (Eq, Show)

-- | The creator whose blocks are terminals.
terminalCreator :: Text
terminalCreator = "com.superlogical.terminal"

-- | Read a view. Fields hat does not act on are not looked at; an absent
-- or null list is empty, and an enumeration's value hat does not know
-- reads as the protocol says to draw it.
parseView :: Value -> Parser View
parseView = withObject "view" $ \o -> do
    revision <- o .: "revision"
    label <- o .:? "label" .!= ""
    activeWindow <- o .:? "active_window_id"
    windows <- mapM parseWindow =<< o .:? "windows" .!= []
    pure View { revision, label, activeWindow, windows }

parseWindow :: Value -> Parser Window
parseWindow = withObject "window" $ \o -> do
    windowId <- o .: "window_id"
    label <- o .:? "label" .!= ""
    focusedBlock <- o .:? "focused_block_id"
    zoomedBlock <- o .:? "zoomed_block_id"
    layers <- mapM parseLayer =<< o .:? "layers" .!= []
    pure Window { windowId, label, focusedBlock, zoomedBlock, layers }

parseLayer :: Value -> Parser Layer
parseLayer = withObject "layer" $ \o -> do
    kind <- o .: "kind"
    placement <- case kind :: Text of
        "tiled" -> pure Tiled
        _ -> Floating <$> (o .: "bounds" >>= bounds)
    state <- o .:? "state"
    layout <- o .:? "layout" >>= traverse parseLayout
    blocks <- mapM parseBlock =<< o .:? "blocks" .!= []
    pure Layer
        { placement
        , presentation = if state == Just ("minimized" :: Text) then Minimized else Shown
        , layout, blocks }
  where
    bounds = \case
        [x, y, w, h] -> pure Bounds { x, y, w, h }
        other -> fail ("layer bounds of " <> show (length (other :: [Double])) <> " numbers")

parseLayout :: Value -> Parser Layout
parseLayout = withObject "layout node" $ \o -> o .:? "split" >>= \case
    Just s -> flip (withObject "split") s $ \sp -> do
        direction <- sp .: "direction"
        Split (if direction == ("vertical" :: Text) then Vertical else Horizontal)
            <$> sp .: "ratio"
            <*> (sp .: "before" >>= parseLayout)
            <*> (sp .: "after" >>= parseLayout)
    Nothing -> Pane <$> o .: "block_id"

parseBlock :: Value -> Parser Block
parseBlock = withObject "block" $ \o -> do
    blockId <- o .: "block_id"
    creatorName <- o .:? "creator_name"
    pure Block { blockId, creatorName }

-- | The window a session shows.
activeWindowOf :: View -> Maybe Window
activeWindowOf view = view.activeWindow >>= \wid -> find (\w -> w.windowId == wid) view.windows

-- | A window's layers that are drawn, back to front.
shownLayers :: Window -> [Layer]
shownLayers win = [ l | l <- win.layers, l.presentation == Shown ]

-- | The blocks of a layout, first sides first.
layoutBlocks :: Layout -> [BlockId]
layoutBlocks = \case
    Pane b -> [b]
    Split _ _ before after -> layoutBlocks before <> layoutBlocks after

-- | The blocks a window draws: its zoomed block alone, else every block
-- placed in a shown layer, back layer first.
shownBlocks :: Window -> [Block]
shownBlocks win = case win.zoomedBlock of
    Just z | Just b <- find (\b -> b.blockId == z) placed -> [b]
    _ -> placed
  where
    placed =
        [ fromMaybe Block { blockId = bid, creatorName = Nothing }
            (find (\b -> b.blockId == bid) l.blocks)
        | l <- shownLayers win
        , bid <- maybe [] layoutBlocks l.layout ]
