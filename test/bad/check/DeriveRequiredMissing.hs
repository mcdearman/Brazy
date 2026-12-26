module Main where

-- An instance written on its own line that makes a constructor which
-- requires a class has to require it too.
data Switch a where
  On :: (Show a) => Switch a
  Off :: Switch a

deriving instance Enum (Switch a)
