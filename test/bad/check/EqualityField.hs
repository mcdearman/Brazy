module Main where

-- A field's scheme says its variable is Int wherever it is used.
newtype Numeric = Numeric (forall a. (a ~ Int) => a -> a)

main :: IO ()
main = case Numeric id of Numeric f -> print (f True)
