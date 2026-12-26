-- A region is of the kind Region, which no value's type is of: the state of
-- an action cannot be Int.
module Main where

import Control.Monad.ST

weird :: ST Int ()
weird = pure ()

main :: IO ()
main = print (1 :: Int)
