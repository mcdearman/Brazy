module Main where

import Control.Monad.ST
import Control.Monad.ST.Region

class Action s where
  run :: Int -> ST s Int

instance Action Nowhere where
  run x = pure x

instance Action Everywhere where
  run x = pure x

-- runST runs an action of every region: the class is not had of a region
-- that stands for itself, and no instance is picked for it.
main :: IO ()
main = print (runST (run 3))
