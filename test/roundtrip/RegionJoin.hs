-- The second pointer's region is worked out to be part of the region of
-- the action, with the first pointer's: the operators show in its type.
module RegionJoin where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

both p q = do
  a <- read p
  b <- read q
  write p b
  write q a

shown :: ()
shown = both
