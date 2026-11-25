-- | Lengths of time as waits are asked for.
module Hat.Micros
    ( Micros (..)
    ) where

-- | A length of time in microseconds.
newtype Micros = Micros Int
    deriving (Eq, Ord, Show)
