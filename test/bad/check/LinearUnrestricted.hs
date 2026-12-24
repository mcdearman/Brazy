{-# LANGUAGE LinearTypes #-}
module LinearUnrestricted where

-- negate is not linear in what it is given, so it may use it more than
-- once.
bad :: Int %1 -> Int
bad x = negate x
