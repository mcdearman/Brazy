{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

-- Without a kind signature the class is of types of kind Type, and Int#
-- is not one: it is refused where the instance is used.
class Increment a where
  increment :: !a -> a

instance Increment Int# where
  increment x = x +# 1#

main :: IO ()
main = print (boxInt (increment 41#))
