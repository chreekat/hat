module Hat.Rex.ComposeSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Test.Hspec

import Hat.Geometry
import Hat.Rex.Compose
import Hat.Rex.View
import Hat.Server.Render (Frame)
import Hat.Term.Cell qualified as Cell

-- | A screen of the given rows of text.
screen :: [Text] -> V.Vector (V.Vector Cell.Cell)
screen ls = V.fromList [ V.fromList (map (`Cell.glyphCell` Cell.defaultStyle) (T.unpack l)) | l <- ls ]

content :: [Text] -> Maybe Pos -> PaneContent
content ls cursor = PaneContent { cells = screen ls, cursor, footer = Nothing }

rowsText :: Frame -> [Text]
rowsText = map (T.pack . map Cell.baseChar . V.toList) . V.toList

block :: Text -> Block
block n = Block { blockId = BlockId n, creatorName = Just terminalCreator }

-- | A window of two panes side by side, the right one focused.
sideBySide :: Window
sideBySide = Window
    { windowId = WindowId "w1", label = "one"
    , focusedBlock = Just (BlockId "b"), zoomedBlock = Nothing
    , layers =
        [ Layer
            { placement = Tiled, presentation = Shown
            , layout = Just (Split Horizontal 0.5 (Pane (BlockId "a")) (Pane (BlockId "b")))
            , blocks = [block "a", block "b"] } ] }

view :: View
view = View
    { revision = 1, label = "main", activeWindow = Just (WindowId "w1")
    , windows =
        [ sideBySide
        , sideBySide { windowId = WindowId "w2", label = "two", zoomedBlock = Just (BlockId "a") } ] }

size :: Size
size = Size { rows = 4, cols = 11 }

spec :: Spec
spec = describe "Rex frame" $ do
    let panes = Map.fromList
            [ (BlockId "a", content ["left", "pane"] Nothing)
            , (BlockId "b", content ["right-and-more", "", "", "below"] (Just Pos { row = 1, col = 2 })) ]
        status = [V.fromList (map (`Cell.glyphCell` Cell.defaultStyle) "status")]

    it "draws each pane at its place, a border between them, the status under them" $
        rowsText (fst (rexFrame size status sideBySide panes)) `shouldBe`
            [ "left \x2502right"
            , "pane \x2502     "
            , "     \x2502     "
            , "status     " ]

    it "puts the cursor where the focused pane has it" $
        snd (rexFrame size status sideBySide panes) `shouldBe` Just Pos { row = 1, col = 8 }

    it "shows no cursor for a focused pane that hides it, or has it outside its place" $ do
        let cursorAt c = snd . rexFrame size status sideBySide $
                Map.insert (BlockId "b") (content ["x"] c) panes
        cursorAt Nothing `shouldBe` Nothing
        cursorAt (Just Pos { row = 3, col = 0 }) `shouldBe` Nothing
        cursorAt (Just Pos { row = 0, col = 5 }) `shouldBe` Nothing

    it "colours the border beside the focused pane as the active pane's" $ do
        let frame = fst (rexFrame size [] sideBySide panes)
            border r = (frame V.! r V.! 5).style.fg
        -- With two panes each half of the border is its own pane's.
        map border [0, 3] `shouldBe` [Cell.DefaultColor, Cell.Indexed 2]

    it "draws a pane with no content blank, and a zoomed pane over the whole window" $ do
        rowsText (fst (rexFrame size [] sideBySide (Map.delete (BlockId "a") panes)))
            `shouldBe` ["     \x2502right", "     \x2502     ", "     \x2502     ", "     \x2502\&below"]
        rowsText (fst (rexFrame size [] sideBySide { zoomedBlock = Just (BlockId "b") } panes))
            `shouldBe` ["right-and-m", "           ", "           ", "below      "]

    it "draws a floating layer's pane in a border over the panes behind it" $ do
        let floated = sideBySide
                { layers = sideBySide.layers <>
                    [ Layer
                        { placement = Floating Bounds { x = 0.2, y = 0, w = 0.6, h = 0.75 }
                        , presentation = Shown
                        , layout = Just (Pane (BlockId "f"))
                        , blocks = [block "f"] } ] }
        rowsText (fst (rexFrame Size { rows = 4, cols = 10 } [] floated
                (Map.insert (BlockId "f") (content ["over"] Nothing) panes)))
            `shouldBe`
                [ "le\x250c\x2500\x2500\x2500\x2500\x2510ht"
                , "pa\x2502over\x2502  "
                , "  \x2514\x2500\x2500\x2500\x2500\x2518  "
                , "    \x2502\&below" ]

    it "shows a pane's notice in place of a screen, and its footer on its last row" $ do
        let shown = Map.fromList
                [ (BlockId "a", noticeContent "not a\nterminal")
                , (BlockId "b", (content ["one", "two", "three", "four"] Nothing)
                    { footer = Just "Pane is dead" }) ]
        rowsText (fst (rexFrame size status sideBySide shown)) `shouldBe`
            [ "not a\x2502one  "
            , "termi\x2502two  "
            , "     \x2502Pane "
            , "status     " ]

    it "gives a terminal of one row to the window" $
        rowsText (fst (rexFrame Size { rows = 1, cols = 11 } status sideBySide panes))
            `shouldBe` ["left \x2502right"]

    describe "status line" $ do
        let text titles = map (T.pack . map Cell.baseChar . V.toList) (statusRows 50 view titles)

        it "lists the session and its windows as hat's default status line does" $
            text Map.empty `shouldBe`
                ["[main] 1:one* 2:twoZ                   [read-only]"]

        it "shows the focused pane's title" $
            text (Map.fromList [(BlockId "b", "vi"), (BlockId "a", "sh")]) `shouldBe`
                ["[main] 1:one* 2:twoZ              \"vi\" [read-only]"]

        it "is drawn in the status style" $
            fmap (.style.bg) (statusRows 50 view Map.empty !! 0 V.!? 0)
                `shouldBe` Just (Cell.Indexed 2)
