-- | Text that is safe to show.
module Hat.Printable
    ( Printable
    , printable
    , printed
    ) where

import Data.Char (GeneralCategory (..), generalCategory)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as T

-- | Text nothing in which can act on the terminal it is written to.
-- Joining two keeps that: no character that acts is made of ones that do
-- not.
newtype Printable = Printable Text
    deriving (Eq, Ord, Show)
    deriving newtype (Semigroup, Monoid)

-- | A literal is made safe like any other text.
instance IsString Printable where
    fromString = printable . T.pack

-- | Make text from outside safe to show. Control characters and line
-- separators read as spaces; characters that only direct formatting are
-- left out.
printable :: Text -> Printable
printable = Printable . T.concatMap (\c -> case generalCategory c of
    Control -> " "
    LineSeparator -> " "
    ParagraphSeparator -> " "
    Format -> ""
    Surrogate -> ""
    _ -> T.singleton c)

printed :: Printable -> Text
printed (Printable t) = t
