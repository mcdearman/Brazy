-- |
-- The equations of a function, or the alternatives of a case, while they
-- are simplified into Core: each a 'Function', tried in turn. 'desugar'
-- makes them a Core expression, a lambda for each argument they match
-- around statements that try each in turn.
module Core.Temporary.Definition where

import Core.Representation (Representation)
import Core.Temporary.Function (Function)
import qualified Core.Temporary.Function as Function
import Core.Tree.Type (Type)
import Core.Tree.Expression (Expression)
import qualified Core.Tree.Expression as Expression
import qualified Core.Tree.Statements as Statements
import Semantic.Layout (Normal)
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.Definition as Semantic (Definition (..))

data Definition scope
  = Alternative
      { definition :: !(Function scope),
        alternative :: !(Definition scope)
      }
  | Definition
      { definition :: !(Function scope)
      }
  deriving (Show)

instance Shift0.Functor Definition where
  map = Shift.mapDefault

instance Shift.Functor Definition where
  map category = \case
    Alternative {definition, alternative} ->
      Alternative
        { definition = Shift.map category definition,
          alternative = Shift.map category alternative
        }
    Definition {definition} ->
      Definition
        { definition = Shift.map category definition
        }

instance Semigroup (Definition scope) where
  Alternative {definition, alternative} <> next =
    Alternative
      { definition,
        alternative = alternative <> next
      }
  Definition {definition} <> alternative = Alternative {definition, alternative}

simplify :: Semantic.Definition Normal Check scope -> Definition scope
simplify = \case
  Semantic.Definition {definition} ->
    Definition
      { definition = Function.simplify definition
      }
  Semantic.Alternative {definition, alternative} ->
    Alternative
      { definition = Function.simplify definition,
        alternative = simplify alternative
      }
  -- What takes a scheme's parameters all at once is made one function of
  -- them in "Core.Tree.Expression", around what this makes of the rest.
  Semantic.Uncurried {clauses} -> simplify clauses

etaExpandable :: Definition scope -> Bool
etaExpandable = \case
  Definition {definition} -> Function.etaExpandable definition
  Alternative {definition, alternative} ->
    Function.etaExpandable definition || etaExpandable alternative

-- |
-- How the next argument is kept, going by the first alternative that takes
-- one. The others take the same.
kept :: Definition scope -> Representation
kept = \case
  Definition {definition} -> Function.kept definition
  Alternative {definition, alternative}
    | Function.etaExpandable definition -> Function.kept definition
    | otherwise -> kept alternative

-- |
-- The levity at which the next argument is given, going by the first
-- alternative that takes one. The others are checked against the same type.
parameterLevity :: Definition scope -> Type scope
parameterLevity = \case
  Definition {definition} -> Function.parameterLevity definition
  Alternative {definition, alternative}
    | Function.etaExpandable definition -> Function.parameterLevity definition
    | otherwise -> parameterLevity alternative

etaExpand :: Definition scope -> Definition (Scope.SimpleDeclaration ':+ scope)
etaExpand = \case
  Definition {definition} -> Definition {definition = Function.etaExpand definition}
  Alternative {definition, alternative} ->
    Alternative
      { definition = Function.etaExpand definition,
        alternative = etaExpand alternative
      }

desugar :: Definition scope -> Expression scope
desugar cases
  | etaExpandable cases =
      Expression.Lambda
        { representation = kept cases,
          parameterLevity = parameterLevity cases,
          body = desugar $ etaExpand cases
        }
  | otherwise =
      Expression.Join
        { statements = go cases
        }
  where
    go Definition {definition} = Function.desugarUnitary definition
    go Alternative {definition, alternative} =
      Statements.Branch
        { left = Function.desugarUnitary definition,
          right = go alternative
        }

{-# UnorderedRecords Alternative #-}
