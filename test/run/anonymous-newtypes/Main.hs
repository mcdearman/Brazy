-- |
-- Anonymous newtypes, as QML has them: newtype t is a type of its own
-- around t, made with newtype e and taken apart with the pattern newtype p.
module Main where

type Identity = newtype (forall a. a -> a)

wrapId :: Identity
wrapId = newtype id

pair :: Identity -> (Int, Bool)
pair (newtype f) = (f 1, f True)

ids :: [Identity]
ids = [newtype id, newtype (\x -> x)]

-- The scheme said where the newtype is made.
said = newtype (id :: forall a. a -> a)

-- Without a scheme, a newtype is around the type found, as it is.
boxed = newtype 'c'

unboxed :: Char
unboxed = case boxed of newtype c -> c

-- An existential: the type is hidden, and only what is packed with it can
-- use it.
type Counter = newtype (exists s. (s, s -> s, s -> Int))

counter :: Counter
counter = newtype (0 :: Int, (+ 1), id)

listCounter :: Counter
listCounter = newtype ("", ('x' :), length)

run :: Counter -> Int
run (newtype (start, step, out)) = out (step (step start))

data Box = Box (newtype (forall a. [a] -> [a]))

main :: IO ()
main = do
  print (pair wrapId)
  print (map pair ids)
  print (pair said)
  print unboxed
  print (map run [counter, listCounter])
  case Box (newtype reverse) of
    Box (newtype r) -> print (r [1, 2, 3], r "abc")
