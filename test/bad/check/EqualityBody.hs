module Main where

-- Inside, the variable is known to be Int, and Int is not Bool.
truth :: (a ~ Int) => a -> Bool
truth x = x
