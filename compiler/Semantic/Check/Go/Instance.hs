-- |
-- Checking an instance declaration as cells of the table of declarations:
-- its definition (see "Semantic.Check.Go.InstanceDefinition2"), and what it
-- requires, read off its header once that is checked.
module Semantic.Check.Go.Instance (check, solve, Key (..)) where

import Control.Monad.ST (ST)
import qualified Core.Tree.Forall as Core (ForallOver (..), Instance (..))
import qualified Core.Tree.Type as Core.Type (simplify)
import qualified Core.Tree.Type as Type
import Data.Functor.Identity (Identity (..))
import qualified Data.Vector.Strict as Strict.Vector
import Error (cyclicalTypeChecking)
import qualified Graph.Topological as Topological
import Semantic.Check.Context (Context (..))
import Semantic.Check.Go.Definition4 (Solve)
import Semantic.Check.Go.InstanceDefinition2 (Key (..))
import qualified Semantic.Check.Go.InstanceDefinition2 as InstanceDefinition2
import qualified Semantic.Index.Local as Local
import Semantic.Layout (Group)
import Semantic.Shift (shift)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import qualified Semantic.Tree.Combinators.Inferred as Inferred (get)
import Semantic.Tree.Instance (Instance (..))
import qualified Semantic.Tree.Instance as Semantic (Instance (..))
import Semantic.Tree.InstanceDefinition2 (Annotation (..), Header (..), InstanceDefinition2 (..))
import qualified Semantic.Tree.TypePattern as TypePattern
import qualified Semantic.Unify as Unify
import Prelude hiding (head)

check ::
  (Monad solve) =>
  Key scope ->
  Solve solve logical s scope ->
  (declarations (ST s) -> Instance solve' (ST s) Group Check scope) ->
  (declarations (ST s) -> Context s scope) ->
  Instance Identity Identity Group Resolve scope ->
  Instance solve (Topological.Formula declarations s) Group Check scope
check key solve reflection information Instance {startPosition, clause, definition} =
  Instance
    { startPosition,
      clause,
      definition =
        let reflection' declarations = case reflection declarations of
              Instance {definition} -> definition
         in InstanceDefinition2.check startPosition key solve reflection' information definition,
      prerequisites =
        Topological.Formula
          { cycle = cyclicalTypeChecking startPosition,
            run = \declarations -> do
              let Instance {definition} = reflection declarations
              case definition of
                annotation ::: _ -> do
                  Header {parameters, needed, equated} <- case annotation of
                    Standard header -> header
                    DerivedInstance header -> header
                  pure $
                    Solved
                      Core.ForallOver
                        { parameters = shift . TypePattern.typex' <$> parameters,
                          constraints = Inferred.get needed,
                          equations = fmap (\(left, right) -> (Core.Type.simplify left, Core.Type.simplify right)) equated,
                          result =
                            Core.Instance
                              { types = Strict.Vector.fromList [Type.Variable $ Local.Local i | i <- [0 .. length parameters - 1]]
                              }
                        }
          }
    }

solve ::
  Instance (Unify.Solve s) Identity Group Check scope ->
  Unify.Solve s (Instance Identity Identity Group Check scope)
solve Semantic.Instance {startPosition, clause, definition, prerequisites} = do
  definition <- InstanceDefinition2.solve definition
  pure Instance {startPosition, clause, definition, prerequisites}
