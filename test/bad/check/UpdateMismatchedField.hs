module UpdateMismatchedField where

-- No type makes the field's types the same, so it cannot be updated by its
-- name alone, even with a value of the type one constructor holds it at.
data Bad a
  = A {x :: Maybe a}
  | B {x :: [a]}

updated :: Bad Int -> Bad Int
updated value = value {x = Nothing}
