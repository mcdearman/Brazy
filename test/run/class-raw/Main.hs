{-# LANGUAGE MagicHash #-}

module Main where

import Data.Kind (Constraint, RawInt, TYPE)
import GHC.Exts

-- Freddy's example (Dec 27): a class of a type whose values are raw 64-bit
-- numbers, with a method that takes one evaluated.
type Increment :: TYPE RawInt -> Constraint
class Increment a where
  increment :: !a -> a

instance Increment Int# where
  increment x = x +# 1#

-- The class may be required, as any other: the evidence is passed, and the
-- raw number by value.
twice :: (Increment a) => !a -> a
twice x = increment (increment x)

-- A raw number made by the method is held strictly in a local.
thrice :: !Int# -> Int
thrice x = boxInt (increment y)
  where
    y :: !Int#
    y = twice x

main :: IO ()
main = do
  print (boxInt (increment 41#))
  print (boxInt (twice 40#))
  print (thrice 39#)
  print (map (\n -> boxInt (increment (unboxInt n))) [1, 2, 3])
