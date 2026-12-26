module Main where

-- What a signature says is the same as Int has to be Int where it is used.
increment :: (a ~ Int) => a -> Int
increment x = x + 1

main :: IO ()
main = print (increment True)
