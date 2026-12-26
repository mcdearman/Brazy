{-# LANGUAGE MagicHash, StructDeclarations #-}
-- A struct is boxed, so a list may hold it, and so may any type that is
-- given a type: a Maybe, a tuple, a function's result. Each is one block
-- that holds the bits of its Double#s and Int#s.
import GHC.Exts

struct Vec = Vec {vx :: Double#, vy :: Double#}

struct Particle = Particle {name :: String, at :: Vec, steps :: Int#}

-- An unboxed struct in a struct is its words, in place, in the one block.
struct# Pair = Pair Int# Double#

struct Tagged = Tagged {tag :: String, pair :: Pair}

tagged :: Int -> [Tagged]
tagged n = [Tagged (show k) (Pair (unboxInt k) (int2Double# (unboxInt k) *## 0.5##)) | k <- [1 .. n]]

describeTagged :: Tagged -> String
describeTagged (Tagged t (Pair k d)) = t ++ show (boxInt k, boxDouble d)

empty :: [Vec]
empty = []

vecs :: Int -> [Vec]
vecs 0 = []
vecs n = Vec (int2Double# (unboxInt n)) 0.5## : vecs (n - 1)

total :: [Vec] -> Double
total [] = 0
total (Vec x y : rest) = boxDouble (x +## y) + total rest

move :: Particle -> Particle
move p@(Particle _ (Vec x y) k) = p {at = Vec (x +## 1.0##) (y *## 2.0##), steps = k +# 1#}

describe :: Particle -> String
describe (Particle n (Vec x y) k) = n ++ show (boxDouble x, boxDouble y, boxInt k)

-- A polymorphic function is given a struct as its type argument.
firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (Just x : _) = Just x
firstJust (Nothing : rest) = firstJust rest

main :: IO ()
main = do
  print (length empty)
  print (total (vecs 10))
  print (map (\v -> boxDouble (unboxed v)) (vecs 3))
  let ps = [Particle "a" (Vec 1.0## 1.0##) 0#, Particle "b" (Vec 2.0## 3.0##) 5#]
  mapM_ (putStrLn . describe) (map (move . move) ps)
  case firstJust [Nothing, Just (Vec 7.0## 8.0##), Just (Vec 9.0## 9.0##)] of
    Just (Vec x y) -> print (boxDouble x, boxDouble y)
    Nothing -> putStrLn "none"
  print (sum (map (\(v, n) -> boxDouble (vx v) * n) (zip (vecs 4) [1, 2, 3, 4])))
  print (map describeTagged (reverse (tagged 3)))
  where
    unboxed v = vx v +## vy v
