module Main where

-- Where constrained generalisation is on, as it is unless turned off, a
-- local function with no signature is generalized over the type that
-- something is required of, so it can be used at both Int and Double.
main :: IO ()
main = do
  let increment x = x + 1
  print (increment (1 :: Int), increment (1.5 :: Double))
