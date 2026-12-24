{-# LANGUAGE_HAZY NoStableImports #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Kind

-- A newtype's field is held as it is: to evaluate the newtype is to
-- evaluate what it holds.
newtype Plain = Plain Int

-- Written with ~, the field is held in a thunk, so the newtype can be
-- evaluated while what it holds is not.
newtype Boxed = Boxed (~Int)

newtype Record = Record {unRecord :: ~Int}

-- With a levity, one newtype is either.
type Either' :: Levity -> Type
newtype Either' s = Either' ~!s Int

forced :: a -> IO String
forced value = do
  result <- try (evaluate value)
  pure $ case result of
    Left problem -> const "forced" (problem :: ErrorCall)
    Right _ -> "not forced"

-- A lazy result: the function evaluates what it gives back, and the newtype
-- keeps the work inside for later.
later :: Int -> Boxed
later n = Boxed (sum [1 .. n])

main :: IO ()
main = do
  putStrLn . ("plain: " ++) =<< forced (Plain undefined)
  putStrLn . ("boxed: " ++) =<< forced (Boxed undefined)
  putStrLn . ("record: " ++) =<< forced (Record undefined)
  putStrLn . ("lazy: " ++) =<< forced (Either' undefined :: Either' Lazy)
  putStrLn . ("strict: " ++) =<< forced (Either' undefined :: Either' Strict)
  case later 10 of
    Boxed n -> print n
  print (unRecord (Record 4))
  print (map unRecord [Record 1, (Record 2) {unRecord = 3}])
