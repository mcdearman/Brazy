module Semantic.Resolve.Go.Scheme where

import Semantic.Resolve.Context (Context)
import Semantic.Stage (Resolve)
import Semantic.Tree.Scheme (Scheme)
import Syntax.Position (Position)
import qualified Syntax.Tree.Scheme as Syntax (Scheme)

resolve :: Context scope -> Syntax.Scheme Position -> Scheme Position Resolve scope
