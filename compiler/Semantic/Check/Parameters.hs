-- |
-- The parameters a scheme names, as Freddy proposed:
--
-- > f :: forall a. (Num a, x :: a, y :: a). a
--
-- They are part of the scheme's context, as what it requires is (see
-- "Core.Tree.Constraints"): a use of @f@ is asked for them as it is asked
-- for the evidence for @Num a@, but gives them itself, by position, as the
-- arguments it is written with first, where the evidence is solved. What
-- has the scheme is one function of the evidence and the parameters, which
-- takes them all at once; it is never given some of them.
--
-- What a use gives for each parameter, and what a definition binds for it,
-- is checked as the arguments of the function the parameters would be if
-- they were written with arrows, @a -> a -> a@ here: 'curried'. That
-- function is only a way of checking them, and is never the type of
-- anything.
module Semantic.Check.Parameters (named, curried) where

import Core.Tree.Constraints (ConstraintsF (Value, levity), ParameterF (..))
import qualified Core.Tree.Constraints as Constraints (parameters)
import Core.Tree.Forall (ForallOver (..))
import Core.Tree.Type (TypeF (Constructor, Function, SchemeFunction))
import qualified Core.Tree.Type as Type (many)
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment ((:+)), Local)
import qualified Semantic.Shift as Shift

-- |
-- The schemes of the parameters a scheme's context names, in terms of the
-- scheme's variables.
named :: ConstraintsF logical scope -> [ForallOver TypeF logical (Local ':+ scope)]
named constraints = [scheme | Parameter {scheme} <- Constraints.parameters constraints]

-- |
-- The function that parameters of these schemes would make with what is
-- given for them, if they were written with arrows. A parameter whose scheme
-- is no more than a lazy type is a plain parameter of it; any other has its
-- scheme, as the parameter of a function may.
curried :: [ForallOver TypeF logical scope] -> TypeF logical scope -> TypeF logical scope
curried parameters result = foldr function result parameters
  where
    function scheme@ForallOver {parameters, constraints, equations, result = held} given
      | null parameters,
        null equations,
        Value {levity = Constructor Type2.Lazy} <- constraints =
          Function Type.many (Shift.map (Shift.Unshift $ error "a type variable that nothing binds") held) given
      | otherwise = SchemeFunction Type.many scheme given
