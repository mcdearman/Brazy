-- |
-- Checking the guards of a right-hand side: conditions, which are @Bool@,
-- pattern guards, and @let@s, ending in what the guarded right-hand side
-- gives.
module Semantic.Check.Go.Statements where

import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core
import qualified Core.Tree.Type as Type
import qualified Core.Representation as Representation (Representation (Boxed))
import qualified Semantic.Check.Arrow as Arrow (freshResult)
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Go.Declarations as Declarations
import {-# SOURCE #-} qualified Semantic.Check.Go.Expression as Expression
import qualified Semantic.Check.Linear as Linear
import qualified Semantic.Check.Representation as Representation (known)
import qualified Semantic.Check.Temporary.Pattern as Pattern
import Semantic.Layout (Group)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import qualified Semantic.Tree.Expression as Expression2 (Expression (Evaluated, evaluated, representation))
import qualified Semantic.Tree.Statements as Semantic
import qualified Semantic.Tree.Statements as Solved
import qualified Semantic.Unify as Unify
import qualified Core.Type.Substitute as Type.Substitute

check ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.Statements Semantic.Guard Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Statements Solved.Guard Group Check scope))
check context typex = \case
  Semantic.Done {startPosition, done} -> do
    done <- Expression.check context typex done
    pure $ do
      done <- done
      pure Solved.Done {startPosition, done}
  Semantic.Run {startPosition, effect, after} -> do
    -- A guard may not be looked at, or be looked at where another branch
    -- is taken.
    effect <- Expression.check (Linear.scaledMany context) Core.bool effect
    after <- check context typex after
    pure $ do
      effect <- effect
      after <- after
      pure
        Solved.Run
          { startPosition,
            evidence = Solved Semantic.Bool,
            effect,
            after
          }
  Semantic.Bind {startPosition, patternx, effect, thenx, fail} -> do
    binder <- Arrow.freshResult
    effect <- Expression.check (Linear.scaledMany context) binder effect
    representation <- Representation.known context startPosition binder
    patternx <- Pattern.check context Type.lazy binder patternx
    thenx <- check (Pattern.augment patternx context) (Type.Substitute.shift typex) thenx
    Pattern.sealed context patternx [binder, typex]
    pure $ do
      patternx <- Pattern.solve context patternx
      effect <- effect
      thenx <- thenx
      -- What is not boxed is evaluated before it is matched.
      representation <- representation
      let given = case representation of
            Representation.Boxed -> effect
            _ -> Expression2.Evaluated {representation, evaluated = effect}
      pure
        Solved.Bind
          { startPosition,
            patternx,
            evidence = Solved Semantic.Bool,
            effect = given,
            thenx,
            fail
          }
  Semantic.Let {startPosition, declarations, body} -> do
    Declarations.Checked {inner, checked = declarations, closing} <- Declarations.check context declarations
    body <- check inner (Type.Substitute.shift typex) body
    closing
    pure $ do
      declarations <- declarations
      body <- body
      pure Solved.Let {startPosition, declarations, body}
