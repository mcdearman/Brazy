{-# LANGUAGE InlineFunctions #-}
-- Only a definition at the top of the module can be declared inline.
module InlineUnknown where

inline square, cube

square :: Int -> Int
square x = x * x
