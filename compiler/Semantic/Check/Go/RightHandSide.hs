-- |
-- Checking a right-hand side: its @where@ declarations, and then its body
-- with them in scope.
module Semantic.Check.Go.RightHandSide where

import Control.Monad.ST (ST)
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Go.Body as Body
import {-# SOURCE #-} qualified Semantic.Check.Go.Declarations as Declarations
import Semantic.Layout (Group)
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.RightHandSide as Semantic (RightHandSide (..))
import qualified Semantic.Tree.RightHandSide as Solved
import qualified Semantic.Unify as Unify
import qualified Core.Type.Substitute as Type.Substitute

check ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.RightHandSide Group Resolve scope ->
  ST s (Unify.Solve s (Solved.RightHandSide Group Check scope))
check context typex Semantic.RightHandSide {body, declarations} = do
  Declarations.Checked {Declarations.inner, Declarations.checked = declarations, Declarations.closing} <- Declarations.check context declarations
  body <- Body.check inner (Type.Substitute.shift typex) body
  closing
  pure $ do
    body <- body
    declarations <- declarations
    pure Solved.RightHandSide {body, declarations}
