{-# LANGUAGE MagicHash, StructDeclarations #-}
-- A struct is boxed, so it may be lazy: a parameter that is never looked at
-- is never evaluated, an error that is never needed is never raised, and a
-- struct can be made by a thunk that is evaluated once.
import Control.Exception
import GHC.Exts

struct Vec = Vec {vx :: Double#, vy :: Double#}

lazyVec :: Vec -> Double
lazyVec _ = 1.0

orElse :: Bool -> Vec -> Vec -> Vec
orElse True v _ = v
orElse False _ w = w

norm :: Vec -> Double
norm (Vec x y) = boxDouble (sqrtDouble# (x *## x +## y *## y))

-- The struct is made where a thunk is first evaluated.
grid :: Int -> [Vec]
grid n = [Vec (int2Double# (unboxInt i)) (int2Double# (unboxInt j)) | i <- [1 .. n], j <- [1 .. n]]

-- A selector of a struct takes it lazily, as data's selectors do.
xs :: [Vec] -> [Double]
xs = map (\v -> boxDouble (vx v))

main :: IO ()
main = do
  print (lazyVec undefined)
  print (norm (orElse True (Vec 3.0## 4.0##) (error "not needed")))
  print (norm (orElse False undefined (Vec 6.0## 8.0##)))
  let g = grid 3
  print (length g)
  print (xs (take 4 g))
  print (sum (map norm g) > 0)
  result <- try (evaluate (norm (orElse False (Vec 1.0## 1.0##) (error "needed")))) :: IO (Either ErrorCall Double)
  putStrLn (either (const "caught") show result)
