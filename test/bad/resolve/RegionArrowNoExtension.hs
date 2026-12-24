module RegionArrowNoExtension where

import Control.Monad.ST
import Control.Monad.ST.Region

-- Without the Regions extension, this is an operator - and an operator >.
get :: Pointer s Int -[s]> Int
get = Control.Monad.ST.Region.read
