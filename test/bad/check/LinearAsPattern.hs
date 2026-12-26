{-# LANGUAGE LinearTypes #-}
module LinearAsPattern where

-- What is named twice may be used twice.
again :: Maybe a %1 -> Maybe a
again m@(Just _) = m
again Nothing = Nothing
