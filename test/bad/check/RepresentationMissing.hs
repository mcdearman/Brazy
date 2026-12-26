module RepresentationMissing where

import Data.Kind

-- TYPE is a kind only once it is given a representation.
apply :: forall (a :: TYPE). a -> a
apply x = x
