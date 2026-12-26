-- The monomorphism restriction's second rule (the Haskell report, 4.5.5):
-- a definition at the top of a module that the first rule keeps from being
-- generalized has its type worked out by its uses in the whole module, and
-- only what is still not worked out then is defaulted.
module Main where

data T = T

-- An Int, from f, though show and an instance use it first.
x = 1 + 2

shown = show x

instance Show T where
  show _ = "T " ++ show x

scaled = x * 10

f :: Int -> Int
f n = n + scaled

-- Used at no type but its own: defaulted to Integer, and Double.
big = 2 ^ 70

half = 7 / 2

-- A Double, from y.
quarter = 1 / 4

y :: Double
y = quarter * 2

main :: IO ()
main = do
  putStrLn shown
  print T
  print (f 1)
  print (maxBound `asTypeOf` x == maxBound)
  print big
  print half
  print y
