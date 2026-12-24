module Main where

-- The clauses of a function need not be next to each other, and they may
-- take different numbers of arguments: they are put together as one
-- function, and the clauses with fewer arguments are eta expanded.
notJust :: Maybe Bool -> Maybe Bool
notJust (Just bool) = Just (not bool)

ident :: a -> a
ident v = v

notJust = ident

-- Three clauses with two, one and no arguments, with other bindings between
-- them, tried in the order they are written.
pick :: Int -> Int -> String
pick 0 0 = "both zero"

twice :: Int -> Int
twice n = n * 2

pick 1 = \m -> "one and " ++ show m

pick = \n m -> "the sum is " ++ show (twice (n + m))

main :: IO ()
main = do
  print (notJust (Just True), notJust (Just False), notJust Nothing)
  mapM_ putStrLn [pick 0 0, pick 1 5, pick 0 3, pick 2 2]
