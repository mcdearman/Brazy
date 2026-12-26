module RepresentationBound where

import Data.Kind

-- Nothing says how an a is kept, so there is no saying where the argument
-- is given.
ignore :: forall (r :: Representation) (a :: TYPE r). !a -> Int
ignore _ = 0
