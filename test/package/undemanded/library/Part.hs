-- What is exported here and not defined, and what is imported and is not
-- there, are only wrong when something asks for them. Nothing does.
module Part (whole, missing) where

import Nowhere (nothing)

whole :: Int
whole = 7
