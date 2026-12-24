module RegionJoin where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- What is in either is not in each.
join :: Pointer (r \/ t) Int -> ST r Int
join = read
