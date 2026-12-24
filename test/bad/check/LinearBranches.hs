{-# LANGUAGE LinearTypes #-}
module LinearBranches where

-- Each branch has to use a linear parameter, or none.
maybe :: Bool -> a %1 -> Maybe a
maybe b x = if b then Just x else Nothing
