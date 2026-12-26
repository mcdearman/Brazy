-- A region given with exclusive or and Everywhere is shown as it is worked
-- out, in the same syntax.
module RegionXor where

import Control.Monad.ST
import Control.Monad.ST.Region

flip' :: ST (Not r \/ s) a -> ST (r /\ Not s <+> Everywhere) a
flip' action = action

shown :: ()
shown = flip'
