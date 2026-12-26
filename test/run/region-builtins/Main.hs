{-# LANGUAGE Regions #-}
-- Pointer and the ST arrow are the compiler's own: pointers are compared
-- as places, and an ST arrow is a function whose result is an action, which
-- the checker knows.
module Main where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

bump :: Pointer r Int -[r \/ s]> ()
bump p = modify p (+ 1)

-- An ST arrow is given where a function whose result is an action is wanted,
-- and the other way round.
each :: (a -> ST s ()) -> [a] -> ST s ()
each = mapM_

lifted :: (Pointer r Int -> ST (r \/ s) ()) -> Pointer r Int -[r \/ s]> ()
lifted f = f

twice :: (a -[s]> ()) -> a -[s]> ()
twice f a = f a >> f a

main :: IO ()
main = do
  print (runST (do p <- new 1; q <- new 2; each bump [p, q, p]; a <- read p; b <- read q; pure (a, b)))
  print (runST (do p <- new 0; twice (lifted bump) p; read p))
  print (runST (do p <- new 0; q <- new 0; pure (p == p, p == q)))
  print (runST (do p <- new 5; let { f = twice bump }; f p; f p; read p))
