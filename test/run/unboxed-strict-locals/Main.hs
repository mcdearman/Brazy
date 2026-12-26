{-# LANGUAGE MagicHash #-}

-- Locals of unboxed types beside strict and lazy ones in one let: each is
-- worked out in its group's place, after what it uses, whatever order they
-- are written in, and the functions that use them see their values.
import GHC.Exts

f :: Int -> Int
f n =
  let total :: !Int
      total = boxInt x + later
      x :: !Int#
      x = g 1# +# y
      g :: !Int# -> Int#
      g m = m +# unboxInt n
      y :: !Int#
      y = 7#
      later = boxInt (g y)
   in total

data Box = Box !Double#

scale :: Double -> Box
scale d =
  let factor :: !Double#
      factor = 2.0##
      times :: !Double# -> Double#
      times v = v *## factor
   in Box (times (unboxDouble d))

unbox :: Box -> Double
unbox (Box v) = boxDouble v

main :: IO ()
main = do
  print (f 3)
  print (f 4)
  print (map (unbox . scale) [1.5, 4])
