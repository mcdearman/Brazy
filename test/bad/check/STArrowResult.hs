{-# LANGUAGE Regions #-}
module STArrowResult where

import Control.Monad.ST

-- The result of an ST arrow is what its action gives.
same :: Int -[s]> Bool
same x = pure x
