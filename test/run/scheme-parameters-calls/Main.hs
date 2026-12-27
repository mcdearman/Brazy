{-# LANGUAGE SchemeParameters #-}
-- |
-- A function of a scheme's parameters is one function that takes them all
-- at once, and a call of one that is not known gives them all at once:
-- tools/test.sh looks at the sequent calculus of this.
module Main where

import System.Environment (getArgs)

combine, other :: (p :: Int, q :: Int, r :: Int). Int
combine = p * q + r
other = p + q * r

-- The function is not known here: it is chosen when the program runs.
loop :: ((p :: Int, q :: Int, r :: Int). Int) -> Int -> Int -> Int
loop f = go
  where
    go n acc = if n == 0 then acc else go (n - 1) (f n acc 3 `mod` 1000003)

-- Each is given to loop as it is: a name given where a scheme of the same
-- parameters is wanted is the function it names, and not a function that
-- calls it.
main :: IO ()
main = do
  arguments <- getArgs
  print (([loop combine, loop other] !! length arguments) 1000 0)
