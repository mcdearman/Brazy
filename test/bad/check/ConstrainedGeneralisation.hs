{-# LANGUAGE NoConstrainedGeneralisation #-}
module Main where

main :: IO ()
main = do
  -- Without a signature, increment is of one type, so it cannot be used
  -- at both Int and Double.
  let increment x = x + 1
  print (increment (1 :: Int), increment (1.5 :: Double))
