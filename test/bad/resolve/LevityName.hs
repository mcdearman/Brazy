module LevityName where

import Data.Kind (Levity)

-- A field with a context is a function of its evidence, always a value.
data L s = L ~!s (forall a. Num a => a)
