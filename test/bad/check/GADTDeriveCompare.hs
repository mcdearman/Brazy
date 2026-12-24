module GADTDeriveCompare where

-- Two values could hold different types: the evidence one holds is not for
-- what the other holds.
data Some where
  Some :: (Eq a) => a -> Some
  deriving (Eq)
