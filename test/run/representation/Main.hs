{-# LANGUAGE MagicHash, StructDeclarations #-}
import Data.Kind
import GHC.Exts

-- What a function gives may be kept in any way, if the function only passes
-- it on: apply never has the b in hand.
apply :: forall (r :: Representation) a (b :: TYPE r). (a -> b) -> a -> b
apply function argument = function argument

-- The rest of a computation, given a number. What the rest gives is kept as
-- it says.
withSum :: forall (r :: Representation) (b :: TYPE r). [Int] -> (!Int# -> b) -> b
withSum items next = go 0# items
  where
    go :: !Int# -> [Int] -> b
    go total [] = next total
    go total (item : items) = go (total +# unboxInt item) items

choose :: forall (r :: Representation) (b :: TYPE r). Bool -> (Int -> b) -> (Int -> b) -> b
choose True left _ = left 1
choose False _ right = right 2

-- A variable may be of a kind that is written out in full.
halve :: forall (a :: TYPE RawDouble). (!Double# -> a) -> !Double# -> a
halve next x = next (x /## 2.0##)

struct# Vec = Vec {vx :: Double#, vy :: Double#}

diagonal :: Double -> Vec
diagonal x = Vec (unboxDouble x) (unboxDouble x)

-- Data may hold an unboxed struct, in a strict field, and is boxed itself.
data Shape = Circle !Vec !Double# | Point !Vec

area :: Shape -> Double
area (Circle _ radius) = boxDouble (3.0## *## radius *## radius)
area (Point _) = 0

-- A struct is boxed, as data is: of kind Type.
struct Spot = Spot {px :: Double#, py :: Double#}

point :: Double -> Spot
point x = Spot (unboxDouble x) (unboxDouble x *## 2.0##)

centre :: Shape -> Vec
centre (Circle v _) = v
centre (Point v) = v

main :: IO ()
main = do
  -- One apply, for an Int, an Int#, a Double#, an unboxed struct and a
  -- struct, which is boxed.
  print (apply length [1, 2, 3 :: Int])
  print (boxInt (apply unboxInt 7 +# 1#))
  print (boxDouble (apply unboxDouble 2.5 *## 2.0##))
  print (boxDouble (vy (apply diagonal 1.5)))
  print (map (\p -> boxDouble (py p)) (apply (map point) [1, 2]))
  print (withSum [1 .. 100] (\ !n -> boxInt n))
  print (boxDouble (withSum [1 .. 4] (\ !n -> int2Double# n /## 4.0##)))
  print (boxInt (choose True unboxInt (\_ -> 9#)), choose False show show)
  print (boxDouble (halve (\ !x -> x +## 1.0##) 5.0##))
  print (map area [Circle (diagonal 0) 2.0##, Point (diagonal 1)])
  print (map (\shape -> boxDouble (vx (centre shape))) [Circle (diagonal 3) 2.0##, Point (diagonal 4)])
  if length "abc" > 5 then print (boxInt (error "not reached")) else putStrLn "done"
