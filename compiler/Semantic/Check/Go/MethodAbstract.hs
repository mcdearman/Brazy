-- |
-- Checking a method of a class as the class declares it: its default
-- definition, if it has one, against the method's type.
module Semantic.Check.Go.MethodAbstract where

import Control.Monad.ST (ST)
import qualified Core.Tree.Forall as Simple (ForallOver (..), simplify)
import qualified Core.Type.Substitute as Type.Substitute
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Mask as Mask
import Semantic.Check.Scheme (augmentAnonymous')
import qualified Semantic.Check.Go.Definition as Definition
import qualified Semantic.Check.Parameters as Parameters
import Semantic.Layout (Group)
import Semantic.Shift (shift)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Method (Method (..))
import Semantic.Tree.MethodAbstract (MethodAbstract (..))
import qualified Semantic.Tree.MethodAbstract as Semantic
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

check ::
  Context s scope ->
  Position ->
  Method Check scope ->
  MethodAbstract Group Resolve scope ->
  ST s (Unify.Solve s (MethodAbstract Group Check scope))
check _ _ _ Semantic.Abstract = pure $ do
  pure Abstract
check context position Method {annotation} (Semantic.DefaultResolve definition)
  | scheme@Simple.ForallOver {constraints, result} <- Simple.simplify annotation = do
      context <- augmentAnonymous' position scheme Mask.Runtime context
      -- A default definition binds the parameters the method's scheme
      -- names, as any definition does.
      let named = Parameters.named constraints
      definition <- Definition.checkNaming context (length named) (Type.Substitute.logical (Parameters.curried named result)) (shift definition)
      pure $ do
        definition <- definition
        pure $ DefaultCheck definition
