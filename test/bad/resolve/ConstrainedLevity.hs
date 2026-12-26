-- What requires something is held as a function of the evidence for it,
-- which is always a value, so it cannot be held at a levity.
module ConstrainedLevity where

import Data.Kind (Levity, Type)

type L :: Levity -> Type
data L s = L ~!s (forall a. Num a => a)
