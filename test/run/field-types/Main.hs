module Main where

-- Constructors may hold a field of one name at different types. It is built
-- and matched by that name as each constructor holds it.
data Shape
  = Circle {size :: Int}
  | Square {size :: String}

describe :: Shape -> String
describe Circle {size = radius} = "circle " ++ show (radius + 1)
describe Square {size = side} = "square " ++ side

-- Where the types can be made the same, the field is selected and updated
-- at the types that do it: here, for a @Box Int@.
data Box a
  = Full {item :: a, label :: String}
  | Tagged {label :: String, item :: Int}
  | Empty {label :: String}

box :: Box Int
box = Full {item = 3, label = "full"}

tagged :: Box Int
tagged = Tagged {label = "tagged", item = 4}

-- A field held at a type in one constructor and at a list of a parameter in
-- another is selected where the parameter is the type of what is listed.
data Pair a
  = One {held :: [a]}
  | Two {held :: [Char], other :: a}

pairs :: [Pair Char]
pairs = [One {held = "one"}, Two {held = "two", other = '!'}]

-- A field held at the same type in every constructor, in different places
-- and strictly in one, is selected as before.
data Spread
  = Left' {spread :: Int}
  | Right' {before :: Bool, spread :: !Int}

main :: IO ()
main = do
  putStrLn (describe (Circle {size = 2}))
  putStrLn (describe (Square {size = "two"}))
  print (map item [box, tagged])
  print (map item [box {item = 5}, tagged {item = 6}])
  putStrLn (unwords (map label [box, tagged, Empty {label = "empty"}]))
  putStrLn (concatMap held pairs)
  print (map spread [Left' {spread = 1}, Right' {before = True, spread = 2}])
  case Square {size = "plain"} of
    Square {size} -> putStrLn size
    Circle {} -> putStrLn "wrong"
