module Main where

-- Read would make a value with a constructor that makes its type at a type
-- of its own choosing, which need not be the type read.
data Number a where
  Number :: Int -> Number Int
  deriving (Read)
