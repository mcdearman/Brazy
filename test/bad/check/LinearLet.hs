{-# LANGUAGE LinearTypes #-}
module LinearLet where

-- A local definition of what is linear is used once.
both :: a %1 -> (a, a)
both x = let y = x in (y, y)
