-- The region the checker works out for the action here is everything that
-- is not in the pointer's region, and some more: Not shows in its type.
module RegionNot where

import Control.Monad.ST
import Control.Monad.ST.Region

within :: Pointer r a -> ST t b -> ST (r /\ t) b
within _ _ = undefined

nothing :: ST Nowhere ()
nothing = pure ()

same :: ST x a -> ST x a -> ()
same _ _ = ()

apart pointer action = same (within pointer action) nothing

shown :: ()
shown = apart
