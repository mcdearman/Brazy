module Main where

import Control.Monad.ST
import Control.Monad.ST.Region

-- Freddy's example (Dec 27): a class of regions, with instances for the
-- empty region and the whole one.
class Action s where
  run :: Int -> ST s Int

  -- Which instance was used, for this test to print.
  label :: proxy s -> String

instance Action Nowhere where
  run x = pure x
  label _ = "Nowhere"

instance Action Everywhere where
  run x = pure x
  label _ = "Everywhere"

f :: Int -> ST (s1 \/ s2) Int
f x = pure x

g :: () -> [Int -> ST Nowhere Int]
g () = [run, f]

data P s = P

-- Two regions that are the same whatever their variables are, are the same
-- region, and an instance is looked up for the region written as plainly
-- as it can be.
excluded :: forall s. P s -> String
excluded _ = label (P :: P (s \/ Not s))

shared :: forall s. P s -> String
shared _ = label (P :: P (s /\ Not s))

-- What a signature requires of a region is had of the same region written
-- another way.
given :: forall s. (Action s) => P s -> (String, String, String)
given _ = (label (P :: P (s \/ Nowhere)), label (P :: P (s /\ s)), label (P :: P (Not (Not s))))

-- A superclass over regions.
class (Action s) => Bigger s where
  big :: proxy s -> String

instance Bigger Nowhere where
  big p = "big " ++ label p

viaSuper :: (Bigger s) => P s -> String
viaSuper p = label p

-- The class is asked of the region of the list's actions. Written either
-- way round, the region of run is first made the same as f's, which has
-- unknowns in it, and the class waits until they are worked out: what is
-- found does not depend on the order things are worked out in.
labelled :: (Action s) => [Int -> ST s Int] -> P s -> String
labelled _ p = label p

main :: IO ()
main = do
  -- An action of ST Nowhere can be had, but not run: runST runs an action
  -- of every region, and an action of a region that it could not touch
  -- could still make a place there (see ROADMAP.md, "Classes of regions").
  print (length (g ()))
  putStrLn (label (P :: P (Not Everywhere)))
  putStrLn (label (P :: P (Everywhere /\ Nowhere)))
  putStrLn (label (P :: P (Nowhere <+> Everywhere)))
  putStrLn (excluded (P :: P Int))
  putStrLn (shared (P :: P Int))
  print (given (P :: P Everywhere))
  putStrLn (big (P :: P (Everywhere /\ Nowhere)))
  putStrLn (viaSuper (P :: P (Not Everywhere)))
  putStrLn (labelled [run, f] (P :: P Nowhere))
  putStrLn (labelled [f, run] (P :: P Nowhere))
  putStrLn (let xs = [f, run] in labelled xs (P :: P Everywhere))
  putStrLn (let xs = [f, run, f] in labelled xs (P :: P (Not Nowhere)))
