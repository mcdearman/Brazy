-- |
-- Functions whose arguments have schemes of their own: what such a
-- function is given is checked against the scheme, and inside it the
-- parameter can be used at any type the scheme allows.
module Main where

pair :: (forall a. a -> a) -> (Int, Bool)
pair g = (g 1, g True)

-- A parameter with a scheme, given on to another such function.
again :: (forall a. a -> a) -> (Int, Bool)
again g = pair g

-- Several clauses, one of which does not use it.
choose :: Bool -> (forall a. [a] -> [a]) -> ([Int], String)
choose True f = (f [1, 2], f "ab")
choose False _ = ([], "")

-- A lambda checked against the signature.
lambda :: (forall a. a -> [a]) -> ([Int], String)
lambda = \f -> (f 1, f 'c')

-- A local definition with such a signature.
local :: (Int, Bool)
local = go id
  where
    go :: (forall a. a -> a) -> (Int, Bool)
    go h = (h 2, h False)

-- The scheme is in the other variables of the signature.
mapBoth :: (forall x. [x] -> [x]) -> ([a], [b]) -> ([a], [b])
mapBoth f (as, bs) = (f as, f bs)

-- Given on through a definition with no signature of its own.
viaLet :: (Int, Bool)
viaLet = let h = pair in h id

-- Two branches of the same such type.
either :: Bool -> (forall a. a -> a) -> (Int, Bool)
either b = if b then pair else again

-- A constructor whose type says it holds something with a scheme.
data Identity where
  Identity :: (forall a. a -> a) -> Identity

use :: Identity -> (Int, Bool)
use (Identity f) = (f 3, f True)

main :: IO ()
main = do
  print (pair id)
  print (again (\x -> x))
  print (choose True reverse)
  print (choose False reverse)
  print (lambda (\x -> [x, x]))
  print local
  print (mapBoth (take 1) ([1, 2, 3 :: Int], "xyz"))
  print viaLet
  print (either False id)
  print (use (Identity id))
