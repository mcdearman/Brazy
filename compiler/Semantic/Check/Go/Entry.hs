{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- One thing a constructor's declaration says it holds, checked into what
-- solving it gives: its type, which may have a @forall@ of its own, and how
-- strictly it is held.
module Semantic.Check.Go.Entry where

import Control.Monad.ST (ST)
import qualified Core.Representation as Representation (Representation (Boxed), known)
import qualified Core.Tree.Type as Core
import qualified Data.Vector.Strict as Strict.Vector (empty)
import Error (Position, lazyUnboxedField, varyingRepresentation)
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Go.Type as Type
import qualified Semantic.Check.Temporary.Scheme as Scheme
import qualified Semantic.Check.Temporary.StrictnessAnnotation as StrictnessAnnotation
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.Constraints as Semantic (Constraints (Lazy))
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import Semantic.Tree.Entry (Entry (..))
import qualified Semantic.Tree.Entry as Solved
import qualified Semantic.Tree.Scheme as Semantic (Scheme (..))
import Semantic.Tree.StrictnessAnnotation (StrictnessAnnotation (Strict))
import Semantic.Tree.Type (Type)
import qualified Semantic.Unify as Unify

check ::
  Context s scope ->
  Entry Position Resolve scope ->
  -- | How it is kept, and what it is.
  ST s (Unify.Type s scope, Unify.Solve s (Entry Position Check scope))
check context Entry {startPosition, entry = scheme, strict, multiplicity} = do
  representation <- Unify.fresh Core.representation
  -- The type of what is held: a type, or a type with a @forall@ of its own,
  -- which is boxed.
  entry <- case scheme of
    Semantic.Scheme {parameters, constraints = Semantic.Lazy, result}
      | null parameters -> do
          let plain = Shift.map (Shift.Unshift $ error "a type variable that nothing binds") result
          typex <- Type.check context (Core.represented representation) plain
          pure $ plainScheme startPosition <$> typex
    _ -> do
      Unify.unify context startPosition representation Core.boxed
      scheme <- Scheme.check context scheme
      Scheme.boxed context scheme
      pure $ Scheme.solve context scheme
  strict <- StrictnessAnnotation.check context strict
  multiplicity <- traverse (Type.check context Core.multiplicity) multiplicity
  pure $ (,) representation $ do
    entry <- entry
    strict <- StrictnessAnnotation.solve context strict
    multiplicity <- sequence multiplicity
    representation <- Unify.solve context startPosition representation
    -- A value that is not boxed is always evaluated, so a field for one is
    -- strict, and says so. What is held in a value has to be known where
    -- the type is declared, so that every value is laid out alike.
    case (Representation.known representation, strict) of
      (Nothing, _) -> varyingRepresentation startPosition
      (Just Representation.Boxed, _) -> pure ()
      (_, Strict) -> pure ()
      _ -> lazyUnboxedField startPosition
    pure
      Solved.Entry
        { startPosition,
          entry,
          strict,
          multiplicity,
          representation = Solved representation
        }

-- |
-- A type, as the type with no @forall@ of its own that a constructor holds.
plainScheme :: Position -> Type Position Check scope -> Semantic.Scheme Position Check scope
plainScheme startPosition typex =
  Semantic.Scheme
    { startPosition,
      implicit = True,
      parameters = Strict.Vector.empty,
      constraints = Semantic.Lazy,
      result = shift typex
    }
