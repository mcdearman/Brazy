{-# LANGUAGE MagicHash, StructDeclarations #-}
-- A struct is boxed, so one value of it may be used more than once: given
-- twice to a function, held twice in a tuple, kept by a closure that is
-- called many times. It is counted as data is, and the bits it holds are
-- not.
import GHC.Exts

struct Vec = Vec {vx :: Double#, vy :: Double#}

struct Labelled = Labelled {label :: String, count :: Int#, point :: Vec}

share :: a -> (a, a)
share x = (x, x)

plus :: Vec -> Vec -> Vec
plus (Vec a b) (Vec c d) = Vec (a +## c) (b +## d)

showVec :: Vec -> String
showVec (Vec x y) = show (boxDouble x, boxDouble y)

main :: IO ()
main = do
  case share (Vec 1.0## 2.0##) of (a, b) -> putStrLn (showVec (plus a b))
  let v = Vec 0.25## 4.0##
      twice = plus v v
      shifted = map (\k -> showVec (plus v (Vec (int2Double# (unboxInt k)) 0.0##))) [1, 2, 3]
  putStrLn (showVec twice)
  mapM_ putStrLn shifted
  let l = Labelled "here" 3# v
      ls = replicate 3 l
  print (map (\x -> label x ++ show (boxInt (count x))) ls)
  putStrLn (showVec (foldr plus (Vec 0.0## 0.0##) (map point ls)))
  -- The same struct in two fields of another.
  case Labelled "both" 1# (plus v v) of
    Labelled s n p -> print (s, boxInt n, showVec p, showVec (plus p p))
