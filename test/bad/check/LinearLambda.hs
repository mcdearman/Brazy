{-# LANGUAGE LinearTypes #-}
module LinearLambda where

-- A lambda may be called any number of times.
later :: a %1 -> a
later x = (\_ -> x) ()
