{-# LANGUAGE LinearTypes #-}
module LinearNegate where

-- negate is not linear in what it is given.
negated :: Int %1 -> Int
negated x = - x
