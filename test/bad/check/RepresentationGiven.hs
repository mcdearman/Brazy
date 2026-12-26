module RepresentationGiven where

import Data.Kind

-- Nor can a value kept as nothing says be given to anything.
twice :: forall (r :: Representation) (a :: TYPE r). (!a -> a) -> (Int -> a) -> a
twice step start = step (start 0)
