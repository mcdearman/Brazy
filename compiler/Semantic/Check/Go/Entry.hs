module Semantic.Check.Go.Entry where

import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core
import Error (Position, unsupportedFeaturePolymorphicComponents)
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Go.Type as Type
import qualified Semantic.Check.Temporary.StrictnessAnnotation as StrictnessAnnotation
import qualified Semantic.Shift as Shift
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Entry (Entry (..), Restricted (..))
import qualified Semantic.Tree.Entry as Solved
import qualified Semantic.Tree.Scheme as Semantic (Scheme (Scheme, result))
import qualified Semantic.Unify as Unify

check ::
  Context s scope ->
  Entry Position Resolve scope ->
  ST s (Unify.Solve s (Entry Position Check scope))
check context Entry {startPosition, entry = Canonical Semantic.Scheme {result}, strict} = do
  entry <- pure $ Shift.map (Shift.Unshift $ unsupportedFeaturePolymorphicComponents startPosition) result
  entry <- Type.check context Core.typex entry
  strict <- StrictnessAnnotation.check context strict
  pure $ do
    entry <- entry
    strict <- StrictnessAnnotation.solve context strict
    pure
      Solved.Entry
        { startPosition,
          entry = Restricted entry,
          strict
        }
