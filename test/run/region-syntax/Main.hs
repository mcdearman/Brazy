module Main where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- A region written with Not and Nowhere that is the same as r \/ s, so the
-- function may be used wherever read may.
peek :: Pointer r Int -> ST (r \/ Not r /\ s \/ Nowhere) Int
peek = read

-- And one written with Everywhere and exclusive or.
poke :: Pointer r Int -> Int -> ST ((r \/ s) /\ Everywhere <+> Nowhere) ()
poke = write

-- An action that touches nothing may be given wherever an action of the
-- region Nowhere is wanted.
nothing :: ST Nowhere Int
nothing = pure 7

-- An action of a region that is the same as r \/ t \/ s, written with
-- exclusive or: what is in r and not in t, what is in t, and s.
both :: Pointer r Int -> Pointer t Int -> ST ((r <+> r /\ t) \/ t \/ s) Int
both p q = do
  a <- peek p
  b <- read q
  pure (a + b)

main :: IO ()
main = do
  print (runST (do p <- new 1; poke p 41; peek p))
  print (runST (do p <- new 2; q <- new 3; both p q))
  print (length [nothing])
