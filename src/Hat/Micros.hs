-- | Lengths of time as waits are asked for.
module Hat.Micros
    ( Micros (..)
    , seconds
    , inSeconds
    ) where

import Data.Text (Text)
import Data.Text qualified as T

-- | A length of time in microseconds.
newtype Micros = Micros Int
    deriving (Eq, Ord, Show)

seconds :: Int -> Micros
seconds n = Micros (n * 1_000_000)

-- | A whole number of seconds in words, such as @30 s@.
inSeconds :: Micros -> Text
inSeconds (Micros n) = T.pack (show (n `div` 1_000_000)) <> " s"
