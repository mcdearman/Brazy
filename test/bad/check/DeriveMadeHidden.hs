module Main where

-- Bounded would make a value with a constructor that hides a type: no type
-- says which.
data Some where
  Some :: (Bounded a, Show a) => a -> Some

deriving instance Bounded Some
