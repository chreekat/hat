module Hat.Rex.ComposeSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Char (GeneralCategory (..), generalCategory)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

import Hat.Geometry
import Hat.Gen.Cells
import Hat.Printable (Printable, printable, printed)
import Hat.Rex.Compose
import Hat.Rex.Gen (genWindow, shrinkWindow)
import Hat.Rex.View
import Hat.Server.Render (Frame)
import Hat.Term.Cell qualified as Cell

-- | A screen of the given rows of text.
screen :: [Text] -> V.Vector (V.Vector Cell.Cell)
screen ls = V.fromList [ V.fromList (map (`Cell.glyphCell` Cell.defaultStyle) (T.unpack l)) | l <- ls ]

content :: [Text] -> Maybe Pos -> PaneContent
content ls cursor = Terminal TerminalContent { cells = screen ls, cursor, footer = Nothing }

-- | A pane's content with a line over its last row.
footed :: Printable -> PaneContent -> PaneContent
footed t = \case
    Terminal c -> Terminal c { footer = Just t }
    other -> other

-- | A window with a pane floating over its two tiled ones.
floated :: Window
floated = sideBySide
    { layers = sideBySide.layers <>
        [ Layer
            { placement = Floating Bounds { x = 0.2, y = 0, w = 0.6, h = 0.75 }
            , presentation = Shown
            , layout = Just (Pane (BlockId "f"))
            , blocks = [block "f"] } ] }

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

-- | A window on a terminal of some size, tiny ones among them, with what
-- its panes show, and the names and titles of its session.
data Drawn = Drawn Size Window (Map.Map BlockId PaneContent) Text (Map.Map BlockId Text)
    deriving (Show)

instance Arbitrary Drawn where
    arbitrary = do
        win <- genWindow
        sz <- Size <$> (fromIntegral <$> frequency [(1, choose (1, 4 :: Int)), (3, choose (5, 30))])
            <*> (fromIntegral <$> frequency [(1, choose (1, 4 :: Int)), (3, choose (5, 60))])
        let everyone = [ b.blockId | l <- win.layers, b <- l.blocks ]
        contents <- mapM (\bid -> (,) bid <$> oneof
            [ Notice . printable <$> genOutsideText
            , do
                cells <- genGrid
                cursor <- oneof [pure Nothing, Just <$> (Pos <$> choose (0, 12) <*> choose (0, 30))]
                footer <- oneof [pure Nothing, Just . printable <$> genOutsideText]
                pure (Terminal TerminalContent { cells, cursor, footer }) ]) everyone
        shownOnes <- sublistOf contents
        Drawn sz win (Map.fromList shownOnes) <$> genOutsideText
            <*> (Map.fromList <$> mapM (\bid -> (,) bid <$> genOutsideText) everyone)
    shrink (Drawn sz win contents name titles) =
        [ Drawn sz w contents name titles | w <- shrinkWindow win ]
            <> [ Drawn sz win (Map.delete k contents) name titles | k <- Map.keys contents ]
            <> [ Drawn sz win (Map.insert k c' contents) name titles
               | (k, c) <- Map.toList contents, c' <- lesser c ]
            <> [ Drawn sz win contents name' titles | name' <- shrinkText name ]
            <> [ Drawn sz win contents name (Map.delete k titles) | k <- Map.keys titles ]
            <> [ Drawn sz win contents name (Map.insert k t' titles)
               | (k, t) <- Map.toList titles, t' <- shrinkText t ]
            <> [ Drawn sz' win contents name titles
               | sz' <- [ sz { rows = r } | r <- shrink sz.rows, r > 0 ]
                    <> [ sz { cols = c } | c <- shrink sz.cols, c > 0 ] ]
      where
        lesser = \case
            Notice t -> Notice . printable <$> shrinkText (printed t)
            Terminal c -> [ Terminal c { cells = g } | g <- shrinkGrid c.cells ]
                <> [ Terminal c { footer = Nothing } | Just _ <- [c.footer] ]
                <> [ Terminal c { footer = Just (printable t) } | Just f <- [c.footer], t <- shrinkText (printed f) ]
                <> [ Terminal c { cursor = at } | Just p <- [c.cursor], at <- Nothing : map Just (nearer p) ]
        nearer p = [ p { row = r } | r <- shrink p.row, r >= 0 ] <> [ p { col = c } | c <- shrink p.col, c >= 0 ]

-- | What is wrong with a row as a terminal would be sent it.
faults :: V.Vector Cell.Cell -> [String]
faults row = concat
    [ [ "a wide character with no second cell at " <> show i
      | Cell.Glyph _ _ Cell.Wide <- [cell.content]
      , fmap (.content) (row V.!? (i + 1)) /= Just Cell.Continuation ]
        <> [ "a second cell with no wide character at " <> show i
           | Cell.Continuation <- [cell.content]
           , not (i > 0 && isWide (row V.! (i - 1))) ]
        <> [ "the control character " <> show c <> " at " <> show i
           | Cell.Glyph ch marks _ <- [cell.content], c <- ch : marks, generalCategory c == Control ]
    | (i, cell) <- zip [0 :: Int ..] (V.toList row) ]
  where
    isWide cell = case cell.content of
        Cell.Glyph _ _ Cell.Wide -> True
        _ -> False

spec :: Spec
spec = describe "Rex frame" $ do
    prop "is of the terminal's size, every wide character whole, no cell a control character, the cursor in it" $
        \(Drawn sz win contents name titles) ->
            let named = Window
                    { windowId = win.windowId, label = name, focusedBlock = win.focusedBlock
                    , zoomedBlock = win.zoomedBlock, layers = win.layers }
                session = View
                    { revision = 1, label = name, activeWindow = Just win.windowId, windows = [named] }
                status = statusRows (fromIntegral sz.cols) session (printable <$> titles)
                (frame, cursor) = rexFrame sz status win contents
                inside p = p.row >= 0 && p.row < fromIntegral sz.rows && p.col >= 0 && p.col < fromIntegral sz.cols
            in map V.length (V.toList frame) === replicate (fromIntegral sz.rows) (fromIntegral sz.cols)
                .&&. concatMap faults (V.toList frame) === []
                .&&. counterexample ("the cursor at " <> show cursor) (all inside cursor)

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

    it "draws a floating layer's pane in a border over the panes behind it" $
        rowsText (fst (rexFrame Size { rows = 4, cols = 10 } [] floated
                (Map.insert (BlockId "f") (content ["over"] Nothing) panes)))
            `shouldBe`
                [ "le\x250c\x2500\x2500\x2500\x2500\x2510ht"
                , "pa\x2502over\x2502  "
                , "  \x2514\x2500\x2500\x2500\x2500\x2518  "
                , "    \x2502\&below" ]

    it "shows a pane's notice wrapped to its place, and a footer on a pane's last row" $ do
        let shown = Map.fromList
                [ (BlockId "a", Notice "not a terminal")
                , (BlockId "b", footed "Pane is dead" (content ["one", "two", "three", "four"] Nothing)) ]
        rowsText (fst (rexFrame size status sideBySide shown)) `shouldBe`
            [ "not a\x2502one  "
            , " term\x2502two  "
            , "inal \x2502Pane "
            , "status     " ]

    it "shows no cursor in a pane with a footer" $
        snd (rexFrame size status sideBySide
                (Map.adjust (footed "Pane is dead") (BlockId "b") panes))
            `shouldBe` Nothing

    it "draws nothing in a notice that could act on the terminal" $ do
        printable "a\ESC\x9b\x202e b\r\n" `shouldBe` "a   b  "
        let shown = Map.fromList [(BlockId "a", Notice "x\ESC[2Jy\tz")]
        take 2 (rowsText (fst (rexFrame size status sideBySide shown)))
            `shouldBe` ["x [2J\x2502     ", "y z  \x2502     "]

    it "gives a wide character in a notice its two cells" $ do
        let frame = fst (rexFrame size status sideBySide (Map.fromList [(BlockId "a", Notice "\x4e16\&a")]))
        V.toList (V.map (.content) (V.take 3 (frame V.! 0))) `shouldBe`
            [ Cell.Glyph '\x4e16' [] Cell.Wide, Cell.Continuation, Cell.Glyph 'a' [] Cell.Narrow ]

    it "leaves out of a notice only the characters too wide for its place" $ do
        let shown = Map.fromList [(BlockId "a", Notice "\x4e16\&ab")]
        take 2 (rowsText (fst (rexFrame Size { rows = 4, cols = 3 } status sideBySide shown)))
            `shouldBe` ["a\x2502 ", "b\x2502 "]

    it "blanks a wide character the edge of a pane's place cuts in two" $ do
        let wide = Cell.Cell (Cell.Glyph '\x4e16' [] Cell.Wide) Cell.defaultStyle
            row = V.fromList (map (`Cell.glyphCell` Cell.defaultStyle) "abcd")
                <> V.fromList [wide, Cell.Cell Cell.Continuation Cell.defaultStyle]
            cut = Terminal TerminalContent { cells = V.fromList [row], cursor = Nothing, footer = Nothing }
        take 1 (rowsText (fst (rexFrame size status sideBySide (Map.insert (BlockId "a") cut panes))))
            `shouldBe` ["abcd \x2502right"]

    it "draws a frame of the terminal's size however little room a floating layer has" $
        sequence_
            [ (V.length frame, map V.length (V.toList frame))
                `shouldBe` (rows, replicate rows cols)
            | rows <- [1 .. 4], cols <- [1 .. 4]
            , let frame = fst (rexFrame Size { rows = fromIntegral rows, cols = fromIntegral cols }
                    status floated panes) ]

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

        it "shows names and titles as text, whatever they hold" $ do
            let strange = View
                    { revision = 1, label = "m\ESC[2J"
                    , activeWindow = view.activeWindow, windows = view.windows }
            map (T.take 12) (map (T.pack . map Cell.baseChar . V.toList)
                    (statusRows 60 strange (Map.fromList [(BlockId "b", "#[bg=red]v\ai")])))
                `shouldBe` ["[m [2J] 1:on"]
            map (T.takeEnd 26) (map (T.pack . map Cell.baseChar . V.toList)
                    (statusRows 60 strange (Map.fromList [(BlockId "b", "#[bg=red]v\ai")])))
                `shouldBe` ["\"#[bg=red]v i\" [read-only]"]

        it "is drawn in the status style" $
            fmap (.style.bg) (statusRows 50 view Map.empty !! 0 V.!? 0)
                `shouldBe` Just (Cell.Indexed 2)
