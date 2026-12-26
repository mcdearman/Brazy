module Second (twice) where

import First (missing, whole)

twice :: Int
twice = whole + missing
