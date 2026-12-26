module RegionXor where

import Control.Monad.ST
import Control.Monad.ST.Region

-- Exclusive or is not or: what is in both is in one and not in the other.
both :: ST (r <+> s) a -> ST (r \/ s) a
both action = action
