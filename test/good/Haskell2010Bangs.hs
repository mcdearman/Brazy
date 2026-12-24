{-# LANGUAGE Haskell2010 #-}
-- In Haskell 2010, bang patterns are off, so a ! written straight before
-- what follows it is the operator: this defines (!).
module Haskell2010Bangs where

(!) :: [a] -> Int -> a
xs !n = xs !! n

second :: [a] -> a
second xs = xs !1
