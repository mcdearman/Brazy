-- |
-- A constructor at the top of a module whose strict field holds something
-- that fails is that failure, even where nothing looks inside it: a bang
-- pattern on it fails, as it does in Haskell 2010. The same goes for fields
-- made strict by a levity, and for a newtype held at Strict.
module Main where

import Control.Exception (ErrorCall (..), try)
import Data.Kind (Lazy, Levity, Strict, Type)

data S = S !Int

s :: S
s = S undefined

type Pair :: Levity -> Type -> Type -> Type
data Pair l a b = Pair ~!l a ~!l b

strictPair :: Pair Strict Int Int
strictPair = Pair 1 undefined

lazyPair :: Pair Lazy Int Int
lazyPair = Pair 1 undefined

type Result :: Levity -> Type -> Type
newtype Result l a = Result ~!l a

lazyResult :: Result Lazy Int
lazyResult = Result undefined

strictResult :: Result Strict Int
strictResult = Result undefined

-- An instance-like constant whose strict fields are fine is still a value.
fine :: S
fine = S 3

attempt :: String -> IO () -> IO ()
attempt name action = do
  result <- try action
  case result of
    Left (ErrorCall message) -> putStrLn (name ++ ": " ++ message)
    Right () -> pure ()

main :: IO ()
main = do
  attempt "s" (case s of !_ -> putStrLn "s: should not print")
  attempt "strictPair" (case strictPair of !_ -> putStrLn "strictPair: should not print")
  attempt "lazyPair" (case lazyPair of !_ -> putStrLn "lazyPair: fine")
  attempt "lazyResult" (case lazyResult of !_ -> putStrLn "lazyResult: fine")
  attempt "strictResult" (case strictResult of !_ -> putStrLn "strictResult: should not print")
  attempt "fine" (case fine of !_ -> putStrLn "fine: fine")
