-- |
-- Deep subsumption, as GHC 8 had it and GHC 9 has with DeepSubsumption:
-- functions are compared under their arrows, and a function made to fit
-- (an eta-expansion) is put around what is found. The output is the same
-- as GHC 9.12.4's with RankNTypes, ImpredicativeTypes and DeepSubsumption;
-- without DeepSubsumption GHC refuses all five places below where a name
-- is found at one type and wanted at another.
module Main where

import Control.Exception (SomeException, evaluate, try)

-- Deep skolemisation: a function that gives a polymorphic function after
-- an argument is wanted, and one that is polymorphic outside is found.
g :: (Int -> forall a. a -> a) -> Int
g k = k 1 2 + length (k 3 "ab")

h :: forall a. Int -> a -> a
h _ x = x

-- Deep instantiation of what a function gives, under its arrow.
h2 :: Int -> forall a. a -> a
h2 _ x = x

useIB :: (Int -> Bool -> Bool) -> Bool
useIB f = f 1 True

-- Contravariance: a function that wants a monomorphic argument is used
-- where one that is given a polymorphic one is wanted.
m :: (Int -> Int) -> Int
m f = f 3

usePoly :: ((forall a. a -> a) -> Int) -> Int
usePoly q = q id

-- What the eta-expansion changes: the function made to fit is a lambda,
-- and so a value, even when the one it calls is bottom.
bottom :: forall a. Int -> a -> a
bottom = undefined

back :: Int -> forall a. a -> a
back = bottom

monoBottom :: (Int -> Int) -> Int
monoBottom = undefined

wrapped :: (forall a. a -> a) -> Int
wrapped = monoBottom

forced :: String -> a -> IO ()
forced name value = do
  result <- try (evaluate (value `seq` ()))
  putStrLn $ case result of
    Left exception -> name ++ " is bottom: " ++ takeWhile (/= '\n') (show (exception :: SomeException))
    Right () -> name ++ " is a value"

main :: IO ()
main = do
  print (g h)
  print (useIB h2)
  print (usePoly m)
  forced "back" back
  forced "wrapped" wrapped
  forced "bottom" (bottom :: Int -> Int -> Int)
