{-# LANGUAGE LinearTypes #-}
module LinearLocalUnused where

-- A local definition that holds what is linear has to be used.
dropped :: a %1 -> ()
dropped x = ()
  where
    kept = x
