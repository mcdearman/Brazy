-- |
-- Expressions that are variables, for the modules that "Core.Tree.Expression"
-- itself imports, such as "Core.Tree.TypeLambda" and "Core.Tree.Statements".
-- They reach these functions through this module's .hs-boot file, which
-- only gives their types, and so need nothing of the constructors of
-- 'Expression'.
module Core.Tree.Expression1 where

import Core.Tree.Expression (Expression (..))
import Core.Tree.Instanciation (Instanciation)
import qualified Semantic.Index.Term as Term
import Semantic.Scope (Environment (..), Pattern)
import Semantic.Shift (shift)

variable_ :: Term.Index scope -> Instanciation scope -> Expression scope
variable_ variable instanciation = Variable {variable, instanciation}

patternVariable :: Instanciation scopes -> Expression (Pattern ':+ scopes)
patternVariable = variable_ (Term.Pattern Term.At) . shift
