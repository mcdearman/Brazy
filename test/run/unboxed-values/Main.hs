{-# LANGUAGE MagicHash #-}
-- What is kept as its bits, everywhere that a value can be: given to a
-- function and given by one, held by a closure, by a thunk and by data, beside
-- what is boxed and in any order.
import GHC.Exts

-- An Int# is all 64 bits. An Int has one fewer, so boxing loses the top one.
square :: !Int# -> Int#
square n = n *# n

big :: !Int#
big = 4611686018427387904#

pi# :: !Double#
pi# = 3.25##

-- Held by a function that is given to another.
adder :: !Int# -> String -> !Double# -> (Int -> String)
adder n label x = \k -> label ++ show (boxInt (n +# unboxInt k)) ++ show (boxDouble x)

-- Held by a thunk, which is made and never forced, or forced twice.
lazily :: !Double# -> !Int# -> (Double, Int)
lazily x n = (boxDouble (x *## x), boxInt (n *# n))

-- Data that holds what is boxed and what is not, in this order.
data Mixed = Mixed !Int# String !Double# !Int [Int] | Plain Int | Only !Double#

describe :: Mixed -> String
describe (Mixed n label x k list) = label ++ show (boxInt n, boxDouble x, k, list)
describe (Plain n) = "plain " ++ show n
describe (Only x) = "only " ++ show (boxDouble x)

bump :: Mixed -> Mixed
bump (Mixed n label x k list) = Mixed (n +# 1#) (label ++ "+") (x *## 2.0##) (k + 1) (k : list)
bump other = other

data Record = Record {amount :: !Int#, title :: String, rate :: !Double#} | Other {title :: String, rate :: !Double#}

-- Many arguments, so that some are not in registers.
many :: !Int# -> !Double# -> Int -> !Int# -> !Double# -> String -> !Int# -> !Double# -> Int
many a b c d e f g h = boxInt (a +# d +# g) + c + length f + truncate (boxDouble (b +## e +## h))

-- Given some of what it takes.
part :: [Int -> Int]
part = map (\k n -> boxInt (unboxInt k -# unboxInt n)) [10, 20]

scale :: !Double# -> Double -> Double
scale k x = boxDouble (k *## unboxDouble x)

-- Calls itself, each time with a number that was only just worked out.
integrate :: !Int# -> !Double# -> !Double# -> Double#
integrate 0# _ total = total
integrate n step total =
  let x :: !Double#
      x = int2Double# n *## step
   in integrate (n -# 1#) step (total +## x *## x *## step)

-- A function that is not known gives a number.
twice :: (!Int# -> Int#) -> !Int# -> Int#
twice f n = f (f n)

-- Definitions inside a function are worked out as they are needed, whatever
-- order they are written in, and a function among them may use one.
local :: Int -> Int
local k =
  let a, b, c :: !Int#
      a = b *# 2#
      b = go c
      c = unboxInt k
      go :: !Int# -> Int#
      go n = n +# c
   in boxInt (a +# go 1#)

-- Whichever way is taken gives a number to what comes after.
branch :: Int -> Double -> Double
branch k x =
  let y :: !Double#
      y = if k > 3 then unboxDouble x else if k > 1 then 1.5## else unboxDouble x /## 2.0##
      n :: !Int#
      n = case k of
        1 -> 7#
        2 -> square 5#
        _ -> unboxInt k
   in boxDouble (y +## int2Double# n)

guarded :: Int -> String
guarded k
  | 4# <- unboxInt k = "four"
  | !n <- unboxInt k *# 2#, n >=# 20# = "large " ++ show (boxInt n)
  | otherwise = "other"

main :: IO ()
main = do
  print (boxInt (quotInt# (big *# 2#) 2#), big *# 2# <# 0#, (big +# big) ==# negateInt# (big +# big))
  print (boxInt (quotInt# (square 3037000499#) 1000#), square 3037000500# ==# 9223372037000250000# )
  print (boxInt big, boxInt (big -# 1#), boxDouble pi#, (negateInt# 9#) <# big)
  let plus = adder 40# "n=" 0.5##
  putStrLn (plus 2)
  putStrLn (plus 3)
  let (x, n) = lazily 1.5## 12#
      (_, m) = lazily (0.0## /## 0.0##) 13#
  print (x, n, x, m)
  let mixed = Mixed 7# "m" 0.25## 3 []
  mapM_ (putStrLn . describe) [mixed, bump mixed, bump (bump mixed), Plain 4, Only 9.5##]
  let record = Record {rate = 1.25##, amount = 5#, title = "r"}
      changed = record {rate = rate record +## 1.0##, title = "s"}
  print (map (\r -> (title r, boxDouble (rate r))) [record, changed, Other "o" 2.0##], boxInt (amount changed))
  print (many 1# 2.5## 3 4# 5.5## "six" 7# 8.0##)
  print (map ($ 3) part, map (scale 1.5##) [1, 2, 3])
  print (boxDouble (integrate 1000# 0.001## 0.0##))
  print (boxInt (twice square 3#), boxInt (twice (\ !k -> k -# unboxInt n) 100#))
  print (local 5, map (\k -> branch k 9) [1 .. 5], map guarded [4, 5, 10, 30])
  print (boxInt (quotInt# (negateInt# 7#) 2#), boxInt (remInt# (negateInt# 7#) 2#), boxInt (quotInt# 9# (negateInt# 1#)), boxInt (remInt# 9# (negateInt# 1#)))
