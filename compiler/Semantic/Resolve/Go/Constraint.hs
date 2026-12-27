-- |
-- Resolves one constraint: a class applied to a type variable the scheme
-- binds, with any further type arguments, an equality between two types,
-- or a parameter the scheme names, under @SchemeParameters@.
module Semantic.Resolve.Go.Constraint where

import Error (constraintNonLocal, illegalConstraint, schemeParametersOff)
import {-# SOURCE #-} qualified Semantic.Resolve.Go.Scheme as Scheme (resolve)
import Syntax.Extensions (Extensions (schemeParameters))
import Syntax.Tree.Marked (Marked ((:@)))
import Semantic.Index.Local (Index (Local))
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Index.Type3 as Type3
import Semantic.Resolve.Context (Context (..), (!$), (!=.*))
import qualified Semantic.Resolve.Go.Type as Type (resolve)
import Semantic.Scope (Environment ((:+)), Local)
import Semantic.Stage (Resolve)
import Semantic.Tree.Constraint (Constraint (..))
import Syntax.Position (Position)
import qualified Syntax.Tree.Constraint as Syntax (Constraint (..))
import Prelude hiding (head)

resolve :: Context (Local ':+ scope) -> Syntax.Constraint Position -> Constraint Position Resolve scope
resolve context = \case
  Syntax.Constraint {startPosition, classVariable, typeVariable, arguments}
    | Local head <- context !$ typeVariable ->
        case context !=.* classVariable of
          Type3.Index classx ->
            Constraint
              { startPosition,
                classx = Type2.unlocal classx,
                head,
                arguments = Type.resolve context <$> arguments
              }
          _ -> illegalConstraint startPosition
    | otherwise -> constraintNonLocal startPosition
  Syntax.Equality {startPosition, left, right} ->
    Equality
      { startPosition,
        left = Type.resolve context left,
        right = Type.resolve context right
      }
  Syntax.Parameter {startPosition, name = _ :@ name, scheme}
    | not (schemeParameters (extensions context)) -> schemeParametersOff startPosition
    | otherwise ->
        Parameter
          { startPosition,
            name,
            scheme = Scheme.resolve context scheme
          }
