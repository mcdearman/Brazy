{-# LANGUAGE LinearTypes #-}
module LinearCaseBranches where

-- Each branch of a case uses what is linear as often as every other.
first :: Bool -> a %1 -> a %1 -> a
first b x y = case b of
  True -> x
  False -> y
