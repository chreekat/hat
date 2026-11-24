module Hat.Rex.LayoutSpec (spec) where

import Data.List (nub, sort)
import Data.Text qualified as T
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

import Hat.Geometry
import Hat.Rex.Layout
import Hat.Rex.View
import Hat.Server.Layout (Orientation (..))

-- | A split tree and an area of cells for it.
data Case = Case Layout Rect
    deriving (Show)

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

block :: Int -> BlockId
block = BlockId . T.pack . show

-- | The area a tree needs, plus any slack.
roomy :: Layout -> Gen Rect
roomy t = do
    row <- choose (0, 5)
    col <- choose (0, 5)
    h <- (minExtent Vertical t +) <$> choose (0, 40)
    w <- (minExtent Horizontal t +) <$> choose (0, 120)
    pure Rect { startRow = row, endRow = row + h, startCol = col, endCol = col + w }

instance Arbitrary Case where
    arbitrary = sized $ \s -> do
        t <- tree 0 . succ =<< choose (0, s `div` 4)
        Case t <$> roomy t
    -- Collapse a split to either side, then give the area less slack.
    shrink (Case t r) =
        [ Case t' r | t' <- collapses t ]
            <> [ Case t r { endRow = e } | e <- [r.startRow + minExtent Vertical t .. r.endRow - 1] ]
            <> [ Case t r { endCol = e } | e <- [r.startCol + minExtent Horizontal t .. r.endCol - 1] ]
      where
        collapses = \case
            Pane _ -> []
            Split d q a b -> [a, b]
                <> [ Split d q a' b | a' <- collapses a ]
                <> [ Split d q a b' | b' <- collapses b ]

-- | The smallest rectangle holding every pane of a subtree.
box :: [(BlockId, Rect)] -> Layout -> Rect
box rects t = Rect
    { startRow = minimum (map (.startRow) rs), endRow = maximum (map (.endRow) rs)
    , startCol = minimum (map (.startCol) rs), endCol = maximum (map (.endCol) rs) }
  where
    rs = [ r | b <- layoutBlocks t, Just r <- [lookup b rects] ]

-- | Every split's sides fill the split between them but for one line of
-- border cells.
tiles :: [(BlockId, Rect)] -> Layout -> Bool
tiles rects = \case
    Pane _ -> True
    Split dir _ a b ->
        let (ba, bb) = (box rects a, box rects b)
        in tiles rects a && tiles rects b && case dir of
            Horizontal -> ba.endCol + 1 == bb.startCol
                && (ba.startRow, ba.endRow) == (bb.startRow, bb.endRow)
            Vertical -> ba.endRow + 1 == bb.startRow
                && (ba.startCol, ba.endCol) == (bb.startCol, bb.endCol)

disjoint :: Rect -> Rect -> Bool
disjoint a b = a.endRow <= b.startRow || b.endRow <= a.startRow
    || a.endCol <= b.startCol || b.endCol <= a.startCol

inside :: Rect -> Rect -> Bool
inside outer r = r.startRow >= outer.startRow && r.endRow <= outer.endRow
    && r.startCol >= outer.startCol && r.endCol <= outer.endCol
    && r.startRow < r.endRow && r.startCol < r.endCol

window :: [Layer] -> Window
window layers = Window
    { windowId = WindowId "w", label = "w", focusedBlock = Nothing, zoomedBlock = Nothing, layers }

layer :: Placement -> Layout -> Layer
layer placement t = Layer
    { placement, presentation = Shown, layout = Just t
    , blocks = [ Block { blockId = b, creatorName = Nothing } | b <- layoutBlocks t ] }

rect :: Int -> Int -> Int -> Int -> Rect
rect startRow endRow startCol endCol = Rect { startRow, endRow, startCol, endCol }

spec :: Spec
spec = describe "Rex layout" $ do
    describe "a split tree in an area with room for it" $ do
        prop "places every pane once" $ \(Case t r) ->
            sort (map fst (splitRects r t)) === sort (layoutBlocks t)

        prop "fills the area, one border line between the sides of each split" $ \(Case t r) ->
            let rects = splitRects r t
            in box rects t === r .&&. tiles rects t

    prop "a split tree in any area places panes apart, inside it, each at most once" $
        \(Case t r) (NonNegative h) (NonNegative w) ->
            let area = r { endRow = r.startRow + h, endCol = r.startCol + w }
                rects = splitRects area t
            in conjoin
                [ counterexample "outside or empty" (all (inside area . snd) rects)
                , counterexample "overlapping"
                    (and [ disjoint a b | (i, (_, a)) <- zip [0 :: Int ..] rects
                                        , (j, (_, b)) <- zip [0 ..] rects, i < j ])
                , map fst rects === nub (map fst rects) ]

    it "divides the cells beside the border by the split's ratio" $ do
        let split dir q = Split dir q (Pane (block 0)) (Pane (block 1))
        splitRects (rect 0 24 0 80) (split Horizontal 0.5)
            `shouldBe` [(block 0, rect 0 24 0 40), (block 1, rect 0 24 41 80)]
        splitRects (rect 0 23 0 80) (split Vertical 0.25)
            `shouldBe` [(block 0, rect 0 6 0 80), (block 1, rect 7 23 0 80)]

    describe "a window" $ do
        let two = Split Horizontal 0.5 (Pane (block 0)) (Pane (block 1))
            size = Size { rows = 24, cols = 80 }

        it "gives a lone pane the whole area" $
            windowLayout size (window [layer Tiled (Pane (block 0))])
                `shouldBe` WindowLayout
                    { tiled = [(block 0, rect 0 24 0 80)], floating = [], twoPane = Nothing }

        it "knows how its two panes are divided" $
            (windowLayout size (window [layer Tiled two])).twoPane `shouldBe` Just LeftRight

        it "gives a zoomed pane the whole area and places no other" $
            windowLayout size (window [layer Tiled two]) { zoomedBlock = Just (block 1) }
                `shouldBe` WindowLayout
                    { tiled = [(block 1, rect 0 24 0 80)], floating = [], twoPane = Nothing }

        it "places a floating layer's pane inside the layer's border" $
            (windowLayout size (window
                [ layer Tiled (Pane (block 0))
                , layer (Floating Bounds { x = 0.1, y = 0.25, w = 0.5, h = 0.5 }) (Pane (block 1)) ])).floating
                `shouldBe` [(block 1, rect 7 17 9 47)]

        it "has no floating pane where a border leaves no cell for one" $
            (windowLayout Size { rows = 2, cols = 80 } (window
                [ layer Tiled (Pane (block 0))
                , layer (Floating Bounds { x = 0.1, y = 0.25, w = 0.5, h = 0.5 }) (Pane (block 1)) ])).floating
                `shouldBe` []

        it "leaves out a minimized layer" $
            (windowLayout size (window
                [ layer Tiled (Pane (block 0))
                , (layer (Floating Bounds { x = 0.1, y = 0.25, w = 0.5, h = 0.5 }) (Pane (block 1)))
                    { presentation = Minimized } ])).floating
                `shouldBe` []
