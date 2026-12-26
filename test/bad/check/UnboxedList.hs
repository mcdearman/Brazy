{-# LANGUAGE MagicHash #-}
module UnboxedList where

import GHC.Exts

-- A list holds values of a type of kind Type, and Int# has kind TYPE RawInt.
numbers :: [Int#]
numbers = []
