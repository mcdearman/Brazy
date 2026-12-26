{-# LANGUAGE LinearTypes #-}
module LinearLazyPattern where

-- What a lazy pattern takes apart may be used more than once.
swapped :: (a, b) %1 -> (b, a)
swapped ~(x, y) = (y, x)
