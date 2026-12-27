{-# LANGUAGE SchemeParameters #-}
module SchemeParametersUnbound where

twice :: ((x :: Int, y :: Int). Int) -> Int
twice g = g 1 2

-- A lambda given where a scheme's parameters are wanted binds all of them.
wrong :: Int
wrong = twice (\x -> x)
