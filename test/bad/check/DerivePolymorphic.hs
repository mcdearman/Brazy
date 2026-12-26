module DerivePolymorphic where

-- A function with a forall of its own cannot be shown.
data D = D (forall a. a -> a)
  deriving (Show)
