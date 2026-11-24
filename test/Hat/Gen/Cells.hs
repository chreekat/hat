-- | Generators of what a terminal can hold and of text from outside, for
-- properties of drawing: wide glyphs with their continuation cells,
-- combining marks, and text with everything a careless source can put in
-- it.
module Hat.Gen.Cells
    ( genGlyph
    , genRow
    , genGrid
    , shrinkGrid
    , genOutsideText
    , shrinkText
    ) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Test.QuickCheck

import Hat.Term.Cell

-- | One character as a terminal holds it: a narrow glyph, one with
-- combining marks, or a wide glyph with the cell it continues into.
genGlyph :: Gen [Cell]
genGlyph = do
    style <- elements [defaultStyle, defaultStyle { bold = True }, defaultStyle { fg = Indexed 1 }]
    frequency
        [ (6, (\c -> [Cell (Glyph c [] Narrow) style]) <$> elements "ab xyz09.$")
        , (1, (\c m -> [Cell (Glyph c m Narrow) style]) <$> elements "aeo"
            <*> listOf1 (elements "\x301\x308\x200d"))
        , (2, (\c -> [Cell (Glyph c [] Wide) style, Cell Continuation style])
            <$> elements "\x4e16\x754c\x1f600") ]

-- | A row of up to about so many columns, each wide glyph whole.
genRow :: Int -> Gen (V.Vector Cell)
genRow width = do
    n <- choose (0, width)
    V.fromList . concat <$> vectorOf n genGlyph

-- | A screen's rows, of differing lengths.
genGrid :: Gen (V.Vector (V.Vector Cell))
genGrid = sized $ \s -> do
    rows <- choose (0, min 12 (s + 1))
    V.fromList <$> vectorOf rows (genRow (min 30 (s + 2)))

-- | Fewer rows. A row is never cut: a cut could halve a wide glyph.
shrinkGrid :: V.Vector (V.Vector Cell) -> [V.Vector (V.Vector Cell)]
shrinkGrid = map V.fromList . shrinkList (const []) . V.toList

-- | Text as a server, a program or a user might hand it over: letters,
-- wide and zero-width characters, and the characters that act on a
-- terminal or direct its formatting.
genOutsideText :: Gen Text
genOutsideText = T.pack <$> listOf (frequency
    [ (8, elements "abc xyz #[]{}")
    , (2, elements "\x4e16\x754c\x1f600")
    , (2, elements "\x301\x200b\x200d\xfeff")
    , (3, elements "\ESC\a\b\t\n\r\x7f\x9b\x9d\x90")
    , (1, elements "\x202e\x2066\x2028\x2029") ])

shrinkText :: Text -> [Text]
shrinkText = map T.pack . shrinkList (const []) . T.unpack
