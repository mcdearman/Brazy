module Even (isEven, evens, Parity (..)) where

import Odd (isOdd, odds)

data Parity = EvenParity | OddParity
  deriving (Show)

-- No signature: the binding group is generalised across the two modules.
isEven 0 = True
isEven n = isOdd (n - 1)

evens :: [Int]
evens = 0 : map (+ 1) odds
