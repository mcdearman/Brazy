module Regions where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

inside :: Pointer r Int -> ST (r \/ s) Int
inside = read

-- The same region, written the other way around.
swapped :: Pointer r Int -> ST (s \/ r) Int
swapped = read

-- A region joined with itself is itself.
twice :: Pointer r Int -> ST (r \/ r) Int
twice = read

-- What is in both is in each.
meet :: Pointer (r /\ t) Int -> ST r Int
meet = read

-- Of three regions, touching two of them.
three :: Pointer r Int -> Pointer t Int -> ST (t \/ u \/ r) ()
three p q = do
  a <- read p
  write q a

-- With no signature, what is touched is worked out.
copy p q = read p >>= write q

copied :: Pointer r Int -> Pointer t Int -> ST (r \/ t) ()
copied = copy

-- A place of the state of runST, and one of a region inside it.
counted :: Int
counted = runST (do
  p <- new 1
  region (do
    q <- new 2
    a <- read q
    modify p (+ a))
  read p)

-- IO's state is a region too.
io :: IO Int
io = stToIO (region (new 5 >>= read))

-- Regions that are the same by the laws of sets.
same :: ST r a -> ST r a
same = id

distribute :: ST (r /\ (s \/ t)) a -> ST ((r /\ s) \/ (r /\ t)) a
distribute = same

absorb :: ST (r \/ (r /\ s)) a -> ST r a
absorb = same

associate :: ST ((r \/ s) \/ t) a -> ST (r \/ (s \/ t)) a
associate = same
