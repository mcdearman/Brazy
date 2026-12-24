module NestedForallStrictness where

data T = T !(forall x. !x)
