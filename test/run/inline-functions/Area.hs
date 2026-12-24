{-# LANGUAGE InlineFunctions #-}
-- An inline function of another module is put where it is used there too.
module Area (area) where

inline area

area :: Int -> Int -> Int
area width height = width * height + width + height + width * width - height
