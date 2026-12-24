{-# LANGUAGE LinearTypes #-}
module LinearUnused where

-- A linear parameter has to be used.
dropped :: a %1 -> ()
dropped x = ()
