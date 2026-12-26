{-# LANGUAGE LinearTypes #-}
module LinearArgument where

-- A function that is not linear cannot be given where one that is is
-- wanted.
apply :: (a %1 -> b) -> a %1 -> b
apply f x = f x

plain :: a -> a
plain x = x

bad :: a %1 -> a
bad = apply plain
