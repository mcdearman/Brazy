{-# LANGUAGE SchemeParameters, MagicHash #-}
-- |
-- Parameters named in a scheme are given all at once, as what the scheme
-- requires is: something with such a scheme is not a function, and is
-- never given them one at a time. It may be given where a scheme of the
-- same parameters is wanted, as an argument or as what a constructor
-- holds, and a lambda given there takes them all at once.
module Main where

import Control.Exception (ErrorCall (..), evaluate, try)
import GHC.Exts

add :: (x :: Int, y :: Int). Int
add = x + y

addNum, mulNum :: forall a. (Num a, x :: a, y :: a). a
addNum = x + y
mulNum = x * y

-- Given something that takes a scheme's parameters, which it gives them.
twice :: ((x :: Int, y :: Int). Int) -> Int
twice g = g 1 2 + g 3 4

-- The same, where what is given requires something too: the evidence goes
-- with the parameters.
poly :: (forall a. (Num a, x :: a, y :: a). a) -> (Int, Double)
poly g = (g 1 2, g 0.5 0.25)

-- Held by a constructor.
data Op = Op String ((l :: Int, r :: Int). Int)

runOp :: Op -> Int
runOp (Op _ h) = h 6 7

-- What is not boxed is given as its bits.
raw :: (n :: !Int#, m :: !Int#). Int
raw = boxInt (n *# m)

-- A strict parameter is given evaluated, whether it is used or not.
ignores :: (n :: !Int, m :: Int). Int
ignores = m

class Container f where
  -- A method whose own scheme requires something and names parameters.
  describe :: forall a. (Show a, label :: String, box :: f a). String

newtype Box a = Box a

instance Container Box where
  describe label (Box x) = label ++ ": " ++ show x

-- A local one that uses what is around it, and calls itself.
countdown :: Int -> [Int]
countdown start =
  let go :: (k :: Int, acc :: [Int]). [Int]
      go = if k > start then acc else go (k + 1) (k : acc)
   in go 1 []

-- Parameters, then an argument of the function that is given back.
scale :: (factor :: Int). Int -> Int
scale z = factor * z

main :: IO ()
main = do
  print (twice add, twice addNum, twice (\a b -> a * b))
  let local :: (p :: Int, q :: Int). Int
      local = p - q
  print (twice local)
  -- An if of names, each given the parameters.
  print (twice (if null (countdown 0) then add else local))
  print (poly addNum, poly (\a b -> a * b))
  print (map runOp [Op "add" add, Op "sub" (\a b -> a - b)])
  print (raw 6# 7#)
  print (ignores 1 2)
  thrown <- try (evaluate (ignores (error "given evaluated") 2))
  putStrLn (either (\(ErrorCall message) -> message) show thrown)
  putStrLn (describe "box" (Box (3 :: Int)))
  print (countdown 5)
  print (map (scale 10) [1, 2, 3])
  -- Which of two is given is chosen when the program runs: each branch is
  -- given the parameters, and the evidence with them.
  print (poly (if even (length (countdown 5)) then addNum else mulNum))
