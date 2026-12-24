module LevityArgumentUnknown where

import Data.Kind (Levity, Type)

type Choice :: Levity -> Type
data Choice s = Choice

pick :: Choice s -> ~!s Int -> Int
pick _ _ = 1

-- Where pick is called, s is not known.
wrapped :: Choice s -> Int -> Int
wrapped c x = pick c x
