module Main where

import Control.Monad.ST
import Control.Monad.ST.Region

class Action s where
  run :: Int -> ST s Int

instance Action Nowhere where
  run x = pure x

instance Action Everywhere where
  run x = pure x

data P s = P

-- A region made of two that stand for themselves is neither the empty
-- region nor the whole one, and nothing given here says it has the class.
both :: forall s1 s2. P s1 -> P s2 -> Int -> ST (s1 \/ s2) Int
both _ _ = run

main :: IO ()
main = pure ()
