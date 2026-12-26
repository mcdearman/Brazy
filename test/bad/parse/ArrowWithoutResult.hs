-- An arrow with no type after it. The alternatives the parser tried there
-- start with the same tokens, and each token is said once in the error.
module Main where

f :: Int -> )
f = 1

main :: IO ()
main = print 1
