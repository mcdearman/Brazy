-- A type that nothing uses is still checked when the program is compiled:
-- Maybe is given where a type is wanted.
module Main where

data D = D (Maybe Maybe)

main :: IO ()
main = print (1 :: Int)
