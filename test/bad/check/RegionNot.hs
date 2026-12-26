module RegionNot where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- Everything that is not in a pointer's region does not have the pointer.
peek :: Pointer r Int -> ST (Not r \/ s) Int
peek = read
