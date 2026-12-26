{-# LANGUAGE LinearTypes #-}
-- A parameter that each branch gives to a different function is used at
-- the product of their multiplicities.
module MultiplicityBranches where

import GHC.Types

either' f g c x = if c then f x else g x

shown :: ()
shown = either'
