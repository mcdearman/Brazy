-- forall is a name of a term, but in a type it starts a scheme, as GHC has
-- it, and is no type variable.
module ForallTypeVariable where

f :: forall -> forall
f x = x
