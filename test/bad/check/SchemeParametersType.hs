{-# LANGUAGE SchemeParameters #-}
module SchemeParametersType where

f :: (x :: Int, y :: Bool). Int
f = x

-- The parameters are given in the order the scheme names them.
wrong :: Int
wrong = f True 1
