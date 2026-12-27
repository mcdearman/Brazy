module Main where

import Control.Monad.ST
import Control.Monad.ST.Region

class Action s where
  run :: Int -> ST s Int

instance Action Nowhere where
  run x = pure x

instance Action Everywhere where
  run x = pure x

-- The signature says nothing of Action s.
act :: Int -> ST s Int
act = run

main :: IO ()
main = pure ()
