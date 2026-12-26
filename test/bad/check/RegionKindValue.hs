-- A region is not the type of a value: Maybe is not given one.
{-# LANGUAGE Regions #-}
module Main where

import Control.Monad.ST.Region

nothing :: Maybe Nowhere
nothing = Nothing

main :: IO ()
main = print (1 :: Int)
