module PointerEqual where

import Control.Monad.ST.Region

-- Pointers of two regions are not compared: they cannot be the one place.
same :: Pointer r Int -> Pointer t Int -> Bool
same p q = p == q
