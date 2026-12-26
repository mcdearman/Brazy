module RegionArenaEscape where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- A place of a region's memory cannot leave the region, since the memory
-- is given back when it ends.
leak :: ST s Int
leak = do
  p <- arena (\memory -> allocate memory 1)
  read p
