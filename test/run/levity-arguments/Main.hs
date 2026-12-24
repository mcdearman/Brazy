-- |
-- A function whose parameter has a levity of its own, @~!s a -> b@: where
-- it is called the levity is known, and the argument is evaluated first if
-- it is strict. Inside the function the parameter may have been evaluated
-- or not.
module Main where

import Data.Kind (Lazy, Levity, Strict, Type)
import Debug.Trace (trace)

constant :: ~!s Int -> Int
constant _ = 1

increment :: ~!s Int -> Int
increment x = x + 1

-- The levity is the one a value of another type has.
type Choice :: Levity -> Type
data Choice s = Choice

pick :: Choice s -> ~!s Int -> Int
pick _ _ = 2

-- A constructor whose type gives what it holds a levity.
data Held s where
  Held :: ~!s Int -> Held s

main :: IO ()
main = do
  print ((constant :: ~!Lazy Int -> Int) (trace "lazy, so never" 0))
  print ((constant :: ~!Strict Int -> Int) (trace "strict, so evaluated" 0))
  print (increment 41)
  print (pick (Choice :: Choice Lazy) undefined)
  print (pick (Choice :: Choice Strict) (trace "picked strictly" 0))
  case (Held (trace "held strictly" 1) :: Held Strict) of
    Held _ -> putStrLn "matched"
  case (Held (trace "held lazily, so never" 1) :: Held Lazy) of
    Held _ -> putStrLn "matched"
