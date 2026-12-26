-- The region of an ST arrow is a region.
{-# LANGUAGE Regions #-}
module Main where

import Control.Monad.ST

step :: Int -[Bool]> Int
step x = pure x

main :: IO ()
main = print (1 :: Int)
