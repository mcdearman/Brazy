{-# LANGUAGE LinearTypes #-}
module LinearProduct where

import GHC.Types (MultMin)

-- What is given to g and then to f is used at the product of their
-- multiplicities, which may be more than the lesser of them.
compose :: (b %m -> c) -> (a %n -> b) -> a %(MultMin m n) -> c
compose f g x = f (g x)
