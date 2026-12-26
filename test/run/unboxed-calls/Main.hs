{-# LANGUAGE MagicHash, StructDeclarations #-}
-- What is not boxed, held by closures that take several arguments and are
-- called by what does not know them, by data that refers to itself, and by
-- what is waiting for a result.
import Data.Kind (Representation, TYPE)
import GHC.Exts

triangle :: !Int# -> Int#
triangle 0# = 0#
triangle n = n +# triangle (n -# 1#)

struct# Vec = Vec {vx :: Double#, vy :: Double#}

sumVecs :: Int -> Vec
sumVecs 0 = Vec 0.0## 0.0##
sumVecs n = case sumVecs (n - 1) of
  Vec x y -> Vec (x +## 1.0##) (y +## int2Double# (unboxInt n))

combine :: !Int# -> !Double# -> String -> [Int] -> [Int] -> [String]
combine k x name = zipWith (\a b -> name ++ show (a * boxInt k + b) ++ show (boxDouble x))

three :: !Int# -> !Vec -> Int -> Int -> Int -> Int
three k (Vec a b) = \p q r -> boxInt k + p * q + r + truncate (boxDouble (a *## b))

apply3 :: (Int -> Int -> Int -> Int) -> Int -> Int
apply3 f x = f x (x + 1) (x + 2)

apply1 :: (Int -> Int -> Int -> Int) -> Int -> (Int -> Int -> Int)
apply1 f x = f x

apply2 :: (Int -> Int -> Int -> Int) -> Int -> (Int -> Int)
apply2 f x = f x x

ap :: forall (r :: Representation) a (b :: TYPE r). (a -> b) -> a -> b
ap f x = f x

curried :: (Int -> !Int# -> !Double# -> Int) -> [!Int# -> !Double# -> Int]
curried f = [f 1, f 2]

with :: (!Int# -> !Double# -> Int) -> Int
with g = g 6# 7.0##

data Tree = Leaf !Int# | Node Tree !Double# Tree

build :: Int -> Tree
build 0 = Leaf 3#
build n = Node (build (n - 1)) (int2Double# (unboxInt n)) (build (n - 1))

total :: Tree -> Double#
total (Leaf n) = int2Double# n
total (Node l x r) = total l +## x +## total r

mirror :: Tree -> Tree
mirror (Node l x r) = Node (mirror r) x (mirror l)
mirror t = t

main :: IO ()
main = do
  print (boxInt (triangle 4#), boxInt (triangle 1000#))
  case sumVecs 1000 of Vec x y -> print (boxDouble x, boxDouble y)
  mapM_ putStrLn (combine 6# 0.5## "z" [1, 2, 3] [10, 20, 30])
  let f = three 8# (Vec 2.0## 4.0##)
  print (apply3 f 1, map (\g -> g 3 4) [apply1 f 2, apply1 f 3], map ($ 5) [apply2 f 2, apply2 f 3])
  print (map with (curried (\a !b !c -> a * boxInt b + truncate (boxDouble c))))
  let t = build 6
  print (boxDouble (total t), boxDouble (total (mirror t)), boxDouble (ap total (mirror (mirror t))))
