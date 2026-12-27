{-# LANGUAGE SchemeParameters #-}
module SchemeParametersMethod where

class Shape s where
  area :: (shape :: s, unit :: Int). Int

data Square = Square

-- An instance binds a method's parameters by position, all of them.
instance Shape Square where
  area _ = 4
