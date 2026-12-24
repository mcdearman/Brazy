{-# LANGUAGE LinearTypes #-}
module LinearCase where

-- What a case takes apart of a linear value is linear too.
both :: Maybe a %1 -> [a]
both p = case p of
  Just x -> [x, x]
  Nothing -> []
