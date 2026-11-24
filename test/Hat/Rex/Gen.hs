-- | Generators of Rex layouts and windows.
module Hat.Rex.Gen
    ( block
    , tree
    , collapses
    , genWindow
    , shrinkWindow
    ) where

import Data.Text qualified as T
import Test.QuickCheck

import Hat.Rex.View

block :: Int -> BlockId
block = BlockId . T.pack . show

-- | A tree of the given number of panes, numbered from @from@.
tree :: Int -> Int -> Gen Layout
tree from n
    | n <= 1 = pure (Pane (block from))
    | otherwise = do
        k <- choose (1, n - 1)
        Split <$> elements [Horizontal, Vertical]
            <*> choose (-0.2, 1.2)
            <*> tree from k
            <*> tree (from + k) (n - k)

-- | A tree with a split collapsed to either of its sides.
collapses :: Layout -> [Layout]
collapses = \case
    Pane _ -> []
    Split d q a b -> [a, b]
        <> [ Split d q a' b | a' <- collapses a ]
        <> [ Split d q a b' | b' <- collapses b ]

layer :: Placement -> Layout -> Layer
layer placement t = Layer
    { placement, presentation = Shown, layout = Just t
    , blocks = [ Block { blockId = b, creatorName = Just terminalCreator } | b <- layoutBlocks t ] }

-- | A window of some tiled panes, perhaps with floating layers over
-- them, perhaps zoomed, with a pane focused.
genWindow :: Gen Window
genWindow = sized $ \s -> do
    tiled <- tree 0 . succ =<< choose (0, s `div` 6)
    let panes = length (layoutBlocks tiled)
    floats <- choose (0, 2 :: Int)
    floating <- mapM (\i -> do
        bounds <- Bounds <$> choose (0, 0.9) <*> choose (0, 0.9) <*> choose (0.05, 1) <*> choose (0.05, 1)
        layer (Floating bounds) <$> (tree (panes + 10 * i) =<< choose (1, 2))) [1 .. floats]
    let layers = layer Tiled tiled : floating
        everyone = concatMap (map (.blockId) . (.blocks)) layers
    focused <- elements everyone
    zoomed <- frequency [(4, pure Nothing), (1, Just <$> elements everyone)]
    pure Window
        { windowId = WindowId "w", label = "w", focusedBlock = Just focused, zoomedBlock = zoomed, layers }

-- | Without its zoom, without a floating layer, or with a layout collapsed.
shrinkWindow :: Window -> [Window]
shrinkWindow w =
    [ w { zoomedBlock = Nothing } | Just _ <- [w.zoomedBlock] ]
        <> [ w { layers = take i w.layers <> drop (i + 1) w.layers } | i <- [1 .. length w.layers - 1] ]
        <> [ w { layers = take i w.layers <> [l { layout = Just t' }] <> drop (i + 1) w.layers }
           | (i, l) <- zip [0 ..] w.layers, Just t <- [l.layout], t' <- collapses t ]
