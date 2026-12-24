module RegionEscape where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- The place is of the region that ends: it cannot be given out of it.
leak :: ST s Int
leak = do
  p <- region (new 1)
  read p
