{-# LANGUAGE LinearTypes #-}
-- What a function given what is given to another uses it at is worked out
-- to be the product of their multiplicities: the product shows in its
-- type, and so does the multiplicity it may be used at besides.
module MultiplicityProduct where

import GHC.Types

composed f g x = f (g x)

shown :: ()
shown = composed
