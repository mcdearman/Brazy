{-# LANGUAGE MagicHash, StructDeclarations #-}
-- What holds something that is not boxed is a word longer than what it holds,
-- and is given back whole: when it is taken apart by the one that holds it,
-- when it is taken apart while something else holds it too, when only some of
-- it is wanted, and when it is dropped without being looked at. The counts
-- are checked as this runs, and a block that is left behind at the end is an
-- error.
import GHC.Exts

struct# Vec = Vec {vx :: Double#, vy :: Double#}

-- Only bits, bits beside what is boxed, and nothing at all.
data Item = Bits !Int# !Double# | Mixed String !Vec [Int] !Int# | Plain [Int] | None

items :: Int -> [Item]
items n =
  [ Bits (unboxInt n) 0.5##,
    Mixed (show n) (Vec 1.0## (int2Double# (unboxInt n))) [n, n + 1] 7#,
    Plain [n],
    None
  ]

-- Everything of it is used.
whole :: Item -> Double
whole (Bits n x) = boxDouble (int2Double# n +## x)
whole (Mixed s (Vec x y) list n) = boxDouble (x +## y +## int2Double# n) + fromIntegral (length s + sum list)
whole (Plain list) = fromIntegral (sum list)
whole None = 0

-- Only the bits are, or only what is boxed, or only what it is.
bits, boxes, kind :: Item -> Int
bits (Bits n _) = boxInt n
bits (Mixed _ _ _ n) = boxInt n
bits _ = 0
boxes (Mixed s _ list _) = length s + length list
boxes (Plain list) = length list
boxes _ = 0
kind Bits {} = 1
kind Mixed {} = 2
kind Plain {} = 3
kind None = 4

-- Taken apart and built again, as another of its size and of another size.
change :: Item -> Item
change (Bits n x) = Bits (n +# 1#) (x *## 2.0##)
change (Mixed s v list n) = if length s > 1 then Bits n (vx v) else Mixed ('+' : s) (Vec (vy v) (vx v)) (0 : list) (n *# 2#)
change (Plain list) = Mixed "plain" (Vec 0.25## 0.75##) list 1#
change None = None

-- Functions and thunks that hold bits, called once, twice and never.
holding :: !Int# -> !Vec -> String -> [Int -> String]
holding n v s = [\k -> s ++ show (boxInt n + k), \k -> show (boxDouble (vx v +## vy v)) ++ show k, \_ -> s]

later :: !Int# -> String -> (String, Int)
later n s = (s ++ show (boxInt n), boxInt (n *# n))

main :: IO ()
main = do
  -- Each held by nothing else.
  print (sum (map whole (concatMap items [1 .. 5])))
  print (map bits (items 6), map boxes (items 7), map kind (items 8))
  -- Each held by the list as well.
  let kept = concatMap items [1 .. 5]
  print (sum (map whole kept), sum (map bits kept), sum (map boxes kept), sum (map kind kept))
  print (map whole (map change (map change kept)))
  print (map whole (map change kept), length kept)
  -- Never looked at.
  print (length (concatMap items [1 .. 5]))
  let functions = holding 3# (Vec 1.5## 2.5##) "h"
  print (map ($ 1) functions, map ($ 2) (take 2 functions), length (holding 4# (Vec 0.0## 0.0##) "unused"))
  let (text, _) = later 12# "text"
      (_, number) = later 13# "number"
  print (text, text, number)
