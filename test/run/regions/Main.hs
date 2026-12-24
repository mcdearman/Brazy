module Main where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- A sum kept in a place of a region of its own.
total :: Int -> ST s Int
total n =
  region
    ( do
        p <- new 0
        let loop i = if i > n then pure () else modify p (+ i) >> loop (i + 1)
        loop 1
        read p
    )

-- A place of the region around, touched from regions inside it.
nested :: ST s Int
nested = do
  p <- new 1
  region (write p 5)
  region
    ( do
        q <- new 2
        v <- read q
        w <- read p
        write p (v + w)
    )
  read p

-- An action of one pointer's region runs where more may be touched.
both :: Pointer r Int -> Pointer t Int -> ST (r \/ t \/ s) Int
both p q = do
  a <- read p
  b <- read q
  pure (a + b)

main :: IO ()
main = do
  print (runST (total 10))
  print (runST nested)
  print (runST (do p <- new 3; q <- new 4; both p q))
