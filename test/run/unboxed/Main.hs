{-# LANGUAGE MagicHash #-}
import GHC.Exts

-- Int# and Double# are the values of Int and Double, always evaluated.
-- Int and Double stay boxed: boxInt and unboxInt go between the two.

sumTo :: !Int# -> !Int# -> Int#
sumTo acc 0# = acc
sumTo acc n = sumTo (acc +# n) (n -# 1#)

norm :: !Double# -> !Double# -> Double#
norm x y = sqrtDouble# (x *## x +## y *## y)

-- A field of an unboxed type is strict.
data Point = Point !Double# !Double#

data Tally = Tally {count :: !Int#, label :: String}

size :: Point -> Double
size (Point x y) = boxDouble (norm x y)

top :: !Int#
top = 42#

classify :: !Int# -> String
classify 0# = "zero"
classify 1# = "one"
classify n
  | n <# 0# = "negative"
  | otherwise = "many"

main :: IO ()
main = do
  print (boxInt (sumTo 0# 100#))
  print (boxDouble (norm 3.0## 4.0##))
  print (boxInt (3# *# 4# -# 2#), boxInt (quotInt# 17# 5#), boxInt (remInt# 17# 5#), boxInt (negateInt# 3#))
  print (7# <# 8#, 7# ==# 7#, 7# /=# 7#, 8# >=# 9#, 8# ># 7#, 8# <=# 8#)
  print (2.5## >## 3.5##, 2.5## <## 3.5##, 2.5## ==## 2.5##, 2.5## /=## 2.5##, 1.0## <=## 1.0##, 1.0## >=## 2.0##)
  print (boxDouble (7.0## /## 2.0##), boxDouble (2.0## **## 10.0##), boxDouble (negateDouble# (fabsDouble# (negateDouble# 1.5##))))
  print (boxDouble (int2Double# 7#), boxInt (double2Int# 7.9##), boxInt (double2Int# (negateDouble# 7.9##)))
  let n :: !Int#
      n = unboxInt (length [1, 2, 3 :: Int])
  print (boxInt (n +# top))
  print (boxInt (case unboxInt 5 of !m -> m *# m))
  print (size (Point 6.0## 8.0##))
  let tally = Tally 7# "seven"
  print (boxInt (count tally), label tally)
  print (map (\(Tally k _) -> boxInt (k *# 2#)) [tally, Tally 2# "two"])
  print (map classify' [0, 1, -4, 9])
  where
    classify' x = classify (unboxInt x)
