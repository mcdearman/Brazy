module Main where

-- k wants an argument that it can use at any type, and useMono gives it one
-- of Int alone: k is less general than what is wanted, either way round of
-- an arrow.
k :: (forall a. a -> a) -> Int
k f = f 3 + length (f "ab")

useMono :: ((Int -> Int) -> Int) -> Int
useMono q = q (+ 1)

main :: IO ()
main = print (useMono k)
