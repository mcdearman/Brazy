{-# LANGUAGE InlineFunctions #-}
-- An inline function that uses itself is refused even where it is not used.
module Main where

inline forever

forever :: Int -> Int
forever n = forever (n + 1)

main :: IO ()
main = print 1
