{-# LANGUAGE LinearTypes #-}
module LinearWildcard where

-- A pattern of a linear parameter has to keep all of it.
first :: (a, b) %1 -> a
first (x, _) = x
