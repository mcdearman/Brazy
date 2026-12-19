module Semantic.Check.Go.TypeDefinition where

import Control.Monad.ST (ST)
import Core.Tree.Type ((-#>))
import qualified Core.Tree.Type as Core
import qualified Data.Vector.Strict as Strict.Vector
import Error (unsupportedFeatureGADTs)
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Go.Constraint as Constraint
import qualified Semantic.Check.Go.Constructor as Constructor
import qualified Semantic.Check.Temporary.Method as Method
import qualified Semantic.Check.Temporary.Scheme as Scheme
import qualified Semantic.Check.Temporary.TypePattern as Temporary
import qualified Semantic.Check.Temporary.TypePattern as TypePattern
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.TypeDefinition (TypeDefinition (..))
import Semantic.Tree.TypePattern (TypePattern (..))
import qualified Semantic.Unify as Unify

check ::
  Context s scope ->
  Unify.Type s scope ->
  TypeDefinition Resolve scope ->
  ST s (Unify.Solve s (TypeDefinition Check scope))
check context kind = \case
  ADT
    { position,
      brand,
      constructors,
      selectors,
      parameters
    } ->
      do
        parameters <- traverse fresh parameters
        let kind' = foldr ((-#>) . TypePattern.typex) Core.typex parameters
        Unify.unify context position kind' kind
        context <- pure $ Scheme.augment parameters context
        constructors <- traverse (Constructor.check context) constructors
        pure $ do
          parameters <- traverse TypePattern.solve parameters
          constructors <- sequence constructors
          pure ADT {position, brand, parameters, constructors, selectors}
  Class
    { position,
      methods,
      constraints,
      parameter
    } -> do
      parameter <- fresh parameter
      let kind' = TypePattern.typex parameter -#> Core.constraint
      Unify.unify context position kind' kind
      context <- pure $ Scheme.augment (Strict.Vector.singleton parameter) context
      constraints <- traverse (Constraint.check context) constraints
      methods <- traverse (Method.check context) methods
      pure $ do
        parameter <- TypePattern.solve parameter
        constraints <- sequence constraints
        methods <- traverse (Method.solve context) methods
        pure Class {position, parameter, constraints, methods}
  GADT {position} -> unsupportedFeatureGADTs position
  where
    fresh TypePattern {name, position} = do
      level <- Unify.fresh Core.universe
      typex <- Unify.fresh (Core.typeWith level)
      pure
        Temporary.TypePattern
          { name,
            typex,
            position
          }
