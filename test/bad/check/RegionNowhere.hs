module RegionNowhere where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- An action of the empty region touches nothing, so it cannot read.
peek :: Pointer r Int -> ST Nowhere Int
peek = read
