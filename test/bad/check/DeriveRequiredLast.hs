module Main where

-- What the constructor requires is of the type's last parameter. fmap
-- would make the constructor again at another type, and nothing has the
-- evidence for that one.
data Shown a where
  Shown :: (Show a) => a -> Shown a
  deriving (Functor)
