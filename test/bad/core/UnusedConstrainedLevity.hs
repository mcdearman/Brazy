-- A levity on a field whose scheme requires something, in a type that
-- nothing uses, is refused when the program is compiled.
module Main where

import Data.Kind (Levity, Lazy, Strict, Type)

data L s = L ~!s (forall a. Num a => a)

main :: IO ()
main = print (1 :: Int)
