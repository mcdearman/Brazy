module Main where

import Control.Monad.ST
import Control.Monad.ST.Region

class Scoped s where
  within :: forall t. ST t Int -> ST (s \/ t) Int

instance Scoped Nowhere where
  within action = action

-- The region of within is some part of s, which nothing works out: no
-- instance is chosen for it.
main :: IO ()
main = print (runST (within (pure 5)))
