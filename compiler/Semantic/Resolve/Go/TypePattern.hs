-- |
-- Resolves a type variable where it is bound, as in a @forall@ or the head
-- of a declaration: its name and position carry over, the kind written for
-- it, if there is one, is resolved, and its kind is left to be worked out.
module Semantic.Resolve.Go.TypePattern where

import Semantic.Resolve.Context (Context)
import qualified Semantic.Resolve.Go.Type as Type (resolve)
import Semantic.Stage (Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import Semantic.Tree.TypePattern (TypePattern (..))
import Syntax.Position (Position)
import qualified Syntax.Tree.TypePattern as Syntax

resolve :: Context scope -> Syntax.TypePattern Position -> TypePattern Position Resolve scope
resolve context Syntax.TypePattern {position, name, kind} =
  TypePattern
    { position,
      name,
      kind = Type.resolve context <$> kind,
      typex = Inferred
    }
