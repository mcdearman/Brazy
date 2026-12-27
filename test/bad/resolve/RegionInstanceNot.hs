module Main where

import Control.Monad.ST
import Control.Monad.ST.Region

class Action s where
  run :: Int -> ST s Int

instance Action Nowhere where
  run x = pure x

instance Action Everywhere where
  run x = pure x

-- An instance for a region made with Not would match the empty region,
-- for which there is an instance already, where s is the whole one: which
-- of the two was used would depend on how a region was written.
instance (Action s) => Action (Not s) where
  run x = pure (x + 1)

main :: IO ()
main = pure ()
