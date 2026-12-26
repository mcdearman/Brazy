{-# LANGUAGE MagicHash, StructDeclarations #-}
import GHC.Exts

-- A struct is one block that holds its fields, an Int# or a Double# as its
-- bits. Its fields are always evaluated. It is boxed, so a function may be
-- given one with a ! or without.
struct Vec = Vec {vx :: Double#, vy :: Double#}

struct Particle = Particle {mass :: Double#, steps :: Int#, place :: Double#}

struct Pair = Pair Int# Double#

-- A struct may hold another, and something that is boxed.
struct Named = Named {name :: String, at :: Vec, count :: Int}

-- And data may hold one.
data Shape = Shape !Vec Int

size :: !Vec -> Double
size (Vec x y) = boxDouble (sqrtDouble# (x *## x +## y *## y))

plus :: !Vec -> !Vec -> Vec
plus (Vec a b) (Vec c d) = Vec (a +## c) (b +## d)

scale :: Double -> !Vec -> Vec
scale k (Vec x y) = Vec (unboxDouble k *## x) (unboxDouble k *## y)

-- Matched in several clauses, against what a field holds.
quadrant :: !Vec -> String
quadrant (Vec 0.0## 0.0##) = "origin"
quadrant (Vec x y)
  | x >=## 0.0##, y >=## 0.0## = "first"
  | x <## 0.0##, y >=## 0.0## = "second"
  | otherwise = "lower"

step :: !Particle -> Particle
step particle = particle {steps = steps particle +# 1#, place = place particle +## mass particle}

-- At the top of a module, strictly, as a value.
unit :: !Vec
unit = Vec 1.0## 0.0##

walk :: Int -> !Particle -> Particle
walk 0 particle = particle
walk n particle = walk (n - 1) (step particle)

-- A list holds what is boxed: a Shape, and a Vec as well.
total :: [Shape] -> Vec
total [] = Vec 0.0## 0.0##
total (Shape v _ : shapes) = v `plus` total shapes

rename :: !Named -> Named
rename named = named {name = name named ++ "'", at = plus (at named) unit}

main :: IO ()
main = do
  let v :: !Vec
      v = Vec 3.0## 4.0##
  print (size v)
  print (boxDouble (vx v), boxDouble (vy (plus v v)))
  print (size (total [Shape (Vec 1.0## 2.0##) 1, Shape (Vec 2.0## 2.0##) 2, Shape (scale 2 v) 3]))
  print [quadrant (Vec 0.0## 0.0##), quadrant v, quadrant (Vec (negateDouble# 1.0##) 1.0##), quadrant (Vec 1.0## (negateDouble# 1.0##))]
  let particle :: !Particle
      particle = walk 1000 (Particle 0.5## 0# 0.0##)
  print (boxInt (steps particle), boxDouble (place particle), boxDouble (mass particle))
  case Pair 7# 0.25## of
    Pair n d -> print (boxInt n, boxDouble d)
  print (sum [size (Vec (int2Double# (unboxInt k)) 0.0##) | k <- [1 .. 10]])
  -- Built and updated as a record, and selected from by a selector given
  -- as a function.
  let selected :: (Vec -> Double#) -> [Double]
      selected field = [boxDouble (field Vec {vx = 1.0##, vy = 2.0##}), boxDouble (field Vec {vy = 4.0##, vx = 3.0##}), boxDouble (field unit)]
  print (selected vx)
  let w :: !Vec
      w = Vec {vx = 1.0##, vy = 2.0##} {vy = 9.0##}
  print (boxDouble (vx w), boxDouble (vy w))
  -- One struct in another, beside a String and an Int.
  let named :: !Named
      named = rename (rename (Named "v" v 3))
  putStrLn (name named)
  print (size (at named), count named)
  case named of
    Named {at = Vec x _, count = n} -> print (boxDouble x, n + 1)
