{-# LANGUAGE LinearTypes #-}
module LinearMethod where

class Dupe a where
  dupe :: a %1 -> (a, a)

-- An instance is checked against its class: the method is linear.
instance Dupe Bool where
  dupe x = (x, x)
