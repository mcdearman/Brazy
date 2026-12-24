module GADTDeriveMissing where

-- What the constructor holds evidence for is not what showing it needs.
data Some where
  Some :: (Eq a) => a -> Some
  deriving (Show)
