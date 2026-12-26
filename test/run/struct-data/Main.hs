{-# LANGUAGE MagicHash, StructDeclarations #-}
-- Structs that hold what is boxed, in data of more than one constructor, and
-- updated there; and an error where a struct was to be.
import Control.Exception
import GHC.Exts

struct Vec = Vec {vx :: Double#, vy :: Double#}

struct Boxy = Boxy {p :: Maybe Int, q :: [Int], r :: Vec}

data D = D {at :: !Vec, n :: Int} | E {n :: Int, at :: !Vec}

g :: !Boxy -> Int -> Boxy
g b 0 = b
g (Boxy m xs v) k = g (Boxy (fmap (+ k) m) (k : xs) (Vec (vy v) (vx v))) (k - 1)

bad :: Int -> Vec
bad k = if k > 0 then error "bad" else Vec 1.0## 1.0##

main :: IO ()
main = do
  case g (Boxy (Just 1) [] (Vec 1.0## 2.0##)) 5 of
    Boxy m xs (Vec x y) -> print (m, xs, boxDouble x, boxDouble y)
  let ds = [D (Vec 1.0## 2.0##) 1, E 2 (Vec 3.0## 4.0##)]
  print (map (\d -> boxDouble (vx (at d))) ds, map n ds)
  print (map (\d -> n (d {at = Vec 0.0## 0.0##})) ds)
  print (sum (map (\d -> boxDouble (vy (at (d {n = 9})))) ds))
  let keep = [\ x -> boxDouble (vx (at d) +## unboxDouble x) | d <- ds, _ <- [1, 2 :: Int]]
  print (map ($ 1) keep ++ map ($ 2) keep)
  result <- try (evaluate (boxDouble (vx (bad 1)))) :: IO (Either ErrorCall Double)
  putStrLn (either (const "caught") show result)
  print (boxDouble (vx (bad 0)))
