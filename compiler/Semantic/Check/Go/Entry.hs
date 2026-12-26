{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- One thing a constructor's declaration says it holds, checked into what
-- solving it gives: its type, which may have a @forall@ of its own, and how
-- strictly it is held.
module Semantic.Check.Go.Entry where

import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core
import qualified Data.Vector.Strict as Strict.Vector (empty)
import Error (Position)
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Go.Type as Type
import qualified Semantic.Check.Temporary.Scheme as Scheme
import qualified Semantic.Check.Temporary.StrictnessAnnotation as StrictnessAnnotation
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.Constraints as Semantic (Constraints (Lazy))
import Semantic.Tree.Entry (Entry (..))
import qualified Semantic.Tree.Entry as Solved
import qualified Semantic.Tree.Scheme as Semantic (Scheme (..))
import Semantic.Tree.Type (Type)
import qualified Semantic.Unify as Unify

check ::
  Context s scope ->
  Entry Position Resolve scope ->
  ST s (Unify.Solve s (Entry Position Check scope))
check context Entry {startPosition, entry = scheme, strict, multiplicity} = do
  -- The type of what is held: a type, or a type with a @forall@ of its own.
  entry <- case scheme of
    Semantic.Scheme {parameters, constraints = Semantic.Lazy, result}
      | null parameters -> do
          let plain = Shift.map (Shift.Unshift $ error "a type variable that nothing binds") result
          typex <- Type.check context Core.typex plain
          pure $ plainScheme startPosition <$> typex
    _ -> do
      scheme <- Scheme.check context scheme
      pure $ Scheme.solve context scheme
  strict <- StrictnessAnnotation.check context strict
  multiplicity <- traverse (Type.check context Core.multiplicity) multiplicity
  pure $ do
    entry <- entry
    strict <- StrictnessAnnotation.solve context strict
    multiplicity <- sequence multiplicity
    pure
      Solved.Entry
        { startPosition,
          entry,
          strict,
          multiplicity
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
