{-# LANGUAGE MagicHash, StructDeclarations #-}
import GHC.Exts

-- A struct is held unboxed: its fields are the bits of a Double# and the
-- word of an Int#, in a block that holds nothing that is counted. Its
-- fields are values, so they need no !.
struct Vec = Vec {vx :: Double#, vy :: Double#}

struct Particle = Particle {mass :: Double#, steps :: Int#, place :: Double#}

struct Pair = Pair Int# Double#

size :: Vec -> Double
size (Vec x y) = boxDouble (sqrtDouble# (x *## x +## y *## y))

plus :: Vec -> Vec -> Vec
plus (Vec a b) (Vec c d) = Vec (a +## c) (b +## d)

scale :: Double -> Vec -> Vec
scale k (Vec x y) = Vec (unboxDouble k *## x) (unboxDouble k *## y)

-- Matched in several clauses, against what a field holds.
quadrant :: Vec -> String
quadrant (Vec 0.0## 0.0##) = "origin"
quadrant (Vec x y)
  | x >=## 0.0##, y >=## 0.0## = "first"
  | x <## 0.0##, y >=## 0.0## = "second"
  | otherwise = "lower"

step :: Particle -> Particle
step particle = particle {steps = steps particle +# 1#, place = place particle +## mass particle}

-- At the top of a module, strictly, as a value.
unit :: !Vec
unit = Vec 1.0## 0.0##

walk :: Int -> Particle -> Particle
walk 0 particle = particle
walk n particle = walk (n - 1) (step particle)

main :: IO ()
main = do
  let v = Vec 3.0## 4.0##
  print (size v)
  print (boxDouble (vx v), boxDouble (vy (plus v v)))
  print (size (foldr plus (Vec 0.0## 0.0##) [Vec 1.0## 2.0##, Vec 2.0## 2.0##, scale 2 v]))
  print (map quadrant [Vec 0.0## 0.0##, v, Vec (negateDouble# 1.0##) 1.0##, Vec 1.0## (negateDouble# 1.0##)])
  let particle = walk 1000 (Particle 0.5## 0# 0.0##)
  print (boxInt (steps particle), boxDouble (place particle), boxDouble (mass particle))
  case Pair 7# 0.25## of
    Pair n d -> print (boxInt n, boxDouble d)
  print (sum (map size [Vec (int2Double# (unboxInt k)) 0.0## | k <- [1 .. 10]]))
  -- Built and updated as a record, and selected from by a selector given
  -- as a function.
  let vs = [Vec {vx = 1.0##, vy = 2.0##}, Vec {vy = 4.0##, vx = 3.0##}, unit]
  print (map (\ !d -> boxDouble d) (map vx vs))
  let w = (head vs) {vy = 9.0##}
  print (boxDouble (vx w), boxDouble (vy w))
