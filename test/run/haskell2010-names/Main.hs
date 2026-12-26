-- Names and operators that Hazy's extensions could take for their own,
-- written as the Haskell report has them. With no pragma, they mean what
-- they mean in Haskell 2010.
module Main where

-- Without MagicHash, a # after a name or a number is the operator #.
infixl 6 #

(#) :: Int -> Int -> Int
a # b = a * 10 + b

-- The operators of regions are types: as terms they are a program's own.
infixr 2 \/

(\/) :: Bool -> Bool -> Bool
a \/ b = a || b

infixr 3 /\

(/\) :: Bool -> Bool -> Bool
a /\ b = a && b

-- Without StructDeclarations, struct is a name, even before a constructor.
struct :: Bool -> Int
struct True = 1
struct False = 0

-- forall is reserved only in types, as GHC has it: Haskell 2010 reserves it
-- nowhere, so it is an ordinary name of a term.
forall :: Int -> Int
forall n = n + 1

-- In an expression, a ! is the operator however it is written.
(!) :: [Int] -> Int -> Int
xs ! n = xs !! n

main :: IO ()
main = do
  let x = 1
      y = 2
      xs = [5, 6, 7]
  print (x#y, 3#4, x# y, x #y, 1#2#3)
  print (True \/ False, True /\ False, False \/ True /\ False)
  print (struct True, struct False)
  print (xs !1, xs ! 2, xs!0, map (xs !) [2, 1], map (!1) [xs, [8, 9]])
  let forall' = forall 2
      twice forall = forall + forall
  print (forall', twice 4, let forall = 3 :: Int in forall, [forall | forall <- [9 :: Int]])
