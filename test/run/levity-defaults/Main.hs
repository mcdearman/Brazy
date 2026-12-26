-- |
-- A class's default may give a function of type ~!s a -> b something at
-- the class's levity variable s. The default is put in each instance, where
-- the levity is known: there what is given is evaluated first if s is
-- Strict, and passed as it is if s is Lazy.
module Main where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Kind (Lazy, Levity, Strict, Type)
import Debug.Trace (trace)

type Choice :: Levity -> Type
data Choice s = Choice

pick :: Choice s -> ~!s Int -> Int
pick _ _ = 1

class C s where
  go :: Choice s -> Int -> Int
  go c n = pick c (trace "evaluated" n)

  bottom :: Choice s -> Int
  bottom c = pick c undefined

instance C Lazy

instance C Strict

lazy :: Choice Lazy
lazy = Choice

strict :: Choice Strict
strict = Choice

main :: IO ()
main = do
  print (go lazy 5)
  print (go strict 5)
  print (bottom lazy)
  result <- try (evaluate (bottom strict))
  putStrLn $ case result of
    Left (ErrorCall message) -> "strict: " ++ message
    Right value -> "strict gave " ++ show value
