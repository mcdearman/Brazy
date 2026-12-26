module RepresentationLazy where

import Data.Kind

-- What is given lazily is not evaluated, so it is kept boxed, whatever it
-- is once it is.
constant :: forall (r :: Representation) (a :: TYPE r). a -> Int -> a
constant x _ = x
