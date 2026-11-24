-- | Where a Rex window's panes go on a grid of cells.
--
-- Rex describes a layout in fractions of the window. Cells come from
-- walking the split tree, not from rounding each node's fractional
-- rectangle on its own, so the two sides of a split always have exactly
-- one border cell between them.
module Hat.Rex.Layout
    ( WindowLayout (..)
    , windowLayout
    , splitRects
    , minExtent
    ) where

import Data.List (find)

import Hat.Geometry
import Hat.Rex.View
import Hat.Server.Layout (Orientation (..))

-- | A window's panes placed on its cells.
data WindowLayout = WindowLayout
    { tiled :: [(BlockId, Rect)]
        -- ^ the panes of the layer that fills the window, in layout order
    , floating :: [(BlockId, Rect)]
        -- ^ the panes of the floating layers, back to front, each inside
        -- the border its layer draws around it
    , twoPane :: Maybe Orientation
        -- ^ how the tiled panes are divided when there are exactly two
    }
    deriving (Eq, Show)

-- | Place a window's panes in an area of cells: its zoomed pane over the
-- whole area, else every shown layer's. A pane the area has no cell for
-- is left out.
windowLayout :: Size -> Window -> WindowLayout
windowLayout sz win = case win.zoomedBlock of
    Just z | Just _ <- find (\b -> b.blockId == z) (shownBlocks win) -> WindowLayout
        { tiled = [ (z, whole) | whole.endRow > 0, whole.endCol > 0 ]
        , floating = [], twoPane = Nothing }
    _ -> WindowLayout
        { tiled = concat [ splitRects whole t | (Tiled, t) <- layouts ]
        , floating = concat [ splitRects r t | (Floating b, t) <- layouts, Just r <- [inside b] ]
        , twoPane = case [ t | (Tiled, t) <- layouts ] of
            [Split dir _ (Pane _) (Pane _)] -> Just $ case dir of
                Horizontal -> LeftRight
                Vertical -> TopBottom
            _ -> Nothing
        }
  where
    rows = fromIntegral sz.rows :: Int
    cols = fromIntegral sz.cols :: Int
    whole = Rect { startRow = 0, endRow = rows, startCol = 0, endCol = cols }
    layouts = [ (l.placement, t) | l <- shownLayers win, Just t <- [l.layout] ]
    -- A floating layer's cells within its border: at least one, and the
    -- border within the window. An area with no room for a cell between
    -- two border cells holds no floating layer.
    inside b = do
        (c0, c1) <- span1 cols b.x b.w
        (r0, r1) <- span1 rows b.y b.h
        Just Rect { startRow = r0, endRow = r1, startCol = c0, endCol = c1 }
    span1 n at len
        | n < 3 = Nothing
        | otherwise =
            let lo = max 1 (min (n - 2) (cell n at + 1))
                hi = max (lo + 1) (min (n - 1) (cell n (at + len) - 1))
            in Just (lo, hi)
    cell n f = round (f * fromIntegral n) :: Int

-- | The panes of a layout in a rectangle of cells, in layout order. A
-- split gives its first side the cells its ratio asks for of what is left
-- beside the border cell, within what each side needs to show every pane
-- under it; where the rectangle is too small for that, the first side is
-- served first.
splitRects :: Rect -> Layout -> [(BlockId, Rect)]
splitRects r = \case
    Pane b -> [ (b, r) | r.endRow > r.startRow, r.endCol > r.startCol ]
    Split dir ratio before after ->
        let (from, to) = case dir of
                Horizontal -> (r.startCol, r.endCol)
                Vertical -> (r.startRow, r.endRow)
            n = to - from
            wanted = clampRound (ratio * fromIntegral (n - 1)) n
            first = max 0 . min n $
                max (minExtent dir before) (min (n - 1 - minExtent dir after) wanted)
            second = max 0 (n - 1 - first)
            sub a b = case dir of
                Horizontal -> r { startCol = a, endCol = b }
                Vertical -> r { startRow = a, endRow = b }
        in splitRects (sub from (from + first)) before
            <> splitRects (sub (from + first + 1) (from + first + 1 + second)) after
  where
    -- A ratio that is no number in range still rounds to a cell count.
    clampRound v n
        | isNaN v = 0
        | otherwise = round (max 0 (min (fromIntegral n) v)) :: Int

-- | The fewest cells along a direction that show every pane of a layout.
minExtent :: SplitDirection -> Layout -> Int
minExtent axis = \case
    Pane _ -> 1
    Split dir _ before after
        | dir == axis -> minExtent axis before + 1 + minExtent axis after
        | otherwise -> max (minExtent axis before) (minExtent axis after)
