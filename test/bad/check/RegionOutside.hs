module RegionOutside where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- The place is of a region the action may not touch.
outside :: Pointer r Int -> ST s Int
outside = read
