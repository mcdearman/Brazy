{-# LANGUAGE Regions #-}
module Main where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- Freddy's sketch: read a place, in its region.
get :: Pointer s Int -[s]> Int
get x = read x

-- An ST arrow is a function whose result is an action, so it may be given
-- where one is wanted.
bump :: Pointer r Int -[r \/ s]> ()
bump p = modify p (+ 1)

twice :: (a -[s]> ()) -> a -[s]> ()
twice f a = f a >> f a

-- In an expression, -[ and ]> are what they are written as.
minus :: [Int]
minus = map (\x -> x -[1] !! 0) [2, 3]

main :: IO ()
main = do
  print (runST (do p <- new 41; bump p; get p))
  print (runST (do p <- new 0; twice bump p; read p))
  print minus
