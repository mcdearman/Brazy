{-# LANGUAGE LinearTypes #-}
module LinearGuard where

-- A guard may not be looked at, or be looked at before another is.
choose :: Bool %1 -> Int
choose b
  | b = 1
  | otherwise = 2
