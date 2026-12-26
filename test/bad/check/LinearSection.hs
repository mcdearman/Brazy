{-# LANGUAGE LinearTypes #-}
module LinearSection where

-- A section of a function that is not linear may use its operand more
-- than once.
added :: Int %1 -> [Int]
added x = map (+ x) [1, 2]
