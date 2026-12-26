-- The operators of regions take only regions: Int \/ Bool is a kind error,
-- though it is used where a region goes.
{-# LANGUAGE Regions #-}
module Main where

import Control.Monad.ST
import Control.Monad.ST.Region

weird :: ST (Int \/ Bool) ()
weird = pure ()

main :: IO ()
main = print (1 :: Int)
