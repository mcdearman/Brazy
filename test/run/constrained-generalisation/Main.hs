{-# LANGUAGE NoConstrainedGeneralisation #-}
-- With NoConstrainedGeneralisation, a definition with no signature is not
-- generalized over a type that something is required of. A local one is of
-- the one type its uses say, and one at the top of the module is defaulted.
module Main where

-- Of one type, which is defaulted to Integer: the sum is past 63 bits.
add x y = x + y

-- What is required of nothing may still be generalized over.
twice f x = f (f x)

-- A signature still makes a definition as general as it says.
plus :: (Num a) => a -> a -> a
plus x y = x + y

main :: IO ()
main = do
  print (add (2 ^ 62) (2 ^ 62))
  let increment x = x + 1
  print (twice increment (3 :: Int))
  print (twice not True)
  print (plus (1 :: Int) 2, plus 1.5 (2 :: Double))
