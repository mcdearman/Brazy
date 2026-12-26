-- |
-- Taking apart the type that a function is checked against, and checking
-- the pattern for its parameter against what that type says it is given.
module Semantic.Check.Arrow where

import Control.Monad.ST (ST)
import qualified Core.Tree.Forall as Forall (mono)
import qualified Core.Tree.Type as Core
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Linear as Linear
import Semantic.Check.Instanciate.Entry (EntryInstance)
import qualified Semantic.Check.Instanciate.Entry as EntryInstance (EntryInstance (..), given)
import qualified Semantic.Check.Temporary.Pattern as Pattern
import Semantic.Stage (Resolve)
import qualified Semantic.Tree.Pattern as Semantic
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

-- |
-- What a function whose type is known to be one is given, as the scheme of
-- its parameter says, the multiplicity of its arrow, and what it gives. A
-- function is given its argument as a constructor holds what it holds: a
-- value at a levity, which for @!a -> b@ is strict, or something with a
-- @forall@ of its own. A type that is not known to be a function is made a
-- plain one, of a multiplicity that is worked out where linear names are
-- counted (see "Semantic.Check.Linear").
parameter ::
  Context s scope ->
  Position ->
  Unify.Type s scope ->
  ST s (EntryInstance s scope, Unify.Type s scope, Unify.Type s scope)
parameter context position typex =
  Unify.functionParts typex >>= \case
    Just (multiplicity, scheme, resultType) -> pure (EntryInstance.given position scheme, multiplicity, resultType)
    Nothing -> do
      parameterType <- Unify.fresh Core.typex
      multiplicity <- Linear.arrowMultiplicity context
      resultType <- freshResult
      Unify.unify context position typex (Core.Function multiplicity parameterType resultType)
      pure (EntryInstance.given position (Forall.mono Core.lazy parameterType), multiplicity, resultType)

-- |
-- What a function gives, when nothing is known of it: a type whose values
-- may be kept in any way.
freshResult :: ST s (Unify.Type s scope)
freshResult = do
  representation <- Unify.fresh Core.representation
  Unify.fresh (Core.represented representation)

-- |
-- Check the pattern for a function's parameter against what the function's
-- type says it is given, and give back what the function gives. A name for
-- a parameter with a @forall@ of its own has that type, and can be used at
-- any type it allows.
--
-- What is given at a levity that is not known here to be strict, as for
-- @~!s a -> b@, is bound lazily: whoever calls the function knows the
-- levity and evaluates the argument or not, and inside, what may have
-- been evaluated is taken as what may not have been.
--
-- What the pattern names is bound at the multiplicity of the function's
-- arrow, and counted if that may be @One@: the scope of what it names
-- is ended with 'Linear.close'.
--
-- The levity the function is given its argument at is given back too, as
-- the type says it, for code generation: where it is strict, whoever calls
-- the function evaluates what it gives first, so the parameter is bound to
-- a value (see 'Core.Tree.Expression.byValue'). Where it is a class's
-- variable it becomes strict or lazy where the class's default is put in an
-- instance.
bound ::
  Context s scope ->
  Position ->
  Unify.Type s scope ->
  Semantic.Pattern Position Resolve scope ->
  ST s (Pattern.Pattern s scope, Unify.Type s scope, Unify.Type s scope)
bound context position typex patternx = do
  (given, multiplicity, resultType) <- parameter context position typex
  strict <- Unify.identical (EntryInstance.levity given) Core.strict
  let inside
        | strict || EntryInstance.quantified given = given
        | otherwise = given {EntryInstance.levity = Core.lazy}
  patternx <- Pattern.held Pattern.top context inside patternx
  patternx <- Linear.bind context multiplicity patternx
  pure (patternx, EntryInstance.levity given, resultType)
