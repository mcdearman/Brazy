module Odd (isOdd, odds, parity) where

import Even (isEven, evens, Parity (..))

isOdd 0 = False
isOdd n = isEven (n - 1)

odds :: [Int]
odds = map (+ 1) evens

-- A type from the other module, used in this one.
parity :: Int -> Parity
parity n = if isEven n then EvenParity else OddParity
