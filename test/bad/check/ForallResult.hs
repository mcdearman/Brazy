module ForallResult where

-- What the function gives has to be a function of any type to itself, and
-- this one gives back what it was first given.
wrong :: Int -> forall a. a -> a
wrong n = \_ -> n
