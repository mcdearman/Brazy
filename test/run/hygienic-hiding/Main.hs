module Main where

-- With hygienic hiding (on by default), hiding a name with no list after it
-- hides only a type or class of that name. Prelude has no type named Just, so
-- this hides nothing: the constructor Just is still in scope.
import Prelude hiding (Just)

-- Shape is both a type and its constructor here: only the type is hidden, so
-- the constructor is still in scope, and the name of the type is free for a
-- type of our own.
import Shapes hiding (Shape)

-- These have a Just of their own: Own hides Prelude's to use it.
import qualified Options
import qualified Own

type Shape = Int

area :: Shape
area = size (Shapes.Shape 3)

main :: IO ()
main = do
  print (fmap (+ 1) (Just (1 :: Int)))
  print (size (Shape 2), area)
  print (Own.fromOption (Options.Just 'a'), Own.fromOption Options.None)
