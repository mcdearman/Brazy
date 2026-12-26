{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- One equation or alternative while it is simplified into Core: the
-- patterns it matches its arguments against, then its right-hand side. Eta
-- expansion turns each pattern for an argument still to come into a match
-- on a variable, so that the patterns can become statements.
module Core.Temporary.Function where

import Core.Temporary.RightHandSide (RightHandSide)
import qualified Core.Temporary.RightHandSide as RightHandSide
import Core.Representation (Representation (Boxed))
import qualified Core.Representation as Representation (ofLevity)
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.Forall (ForallOver (..))
import Core.Tree.Statements (Statements)
import qualified Core.Tree.Statements as Statements
import Core.Tree.Type (Type)
import qualified Core.Tree.Type as Type
import qualified Semantic.Index.Term as Term
import Semantic.Layout (Normal)
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import Semantic.Shift0 (shift)
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.Alternative as Semantic (Alternative (..))
import qualified Semantic.Tree.Function as Semantic (Function (..))
import qualified Semantic.Tree.Lambda as Semantic (Lambda)
import qualified Semantic.Tree.Lambda as Semantic.Lambda
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import Semantic.Tree.Pattern (Pattern)
import qualified Semantic.Tree.Pattern as Pattern

data Function scope
  = Plain {plain :: !(RightHandSide scope)}
  | Bound
      { -- | The levity at which the argument is given, as the function's
        -- type says.
        levity :: !(Type scope),
        patternx :: !(Pattern () Check scope),
        body :: !(Function (Scope.Pattern ':+ scope))
      }
  | Bind
      { patternx :: !(Pattern () Check scope),
        variable :: !(Term.Index scope),
        thenx :: !(Function (Scope.Pattern ':+ scope))
      }
  deriving (Show)

instance Shift0.Functor Function where
  map = Shift.mapDefault

instance Shift.Functor Function where
  map category = \case
    Plain {plain} ->
      Plain
        { plain = Shift.map category plain
        }
    Bound {levity, patternx, body} ->
      Bound
        { levity = Shift.map category levity,
          patternx = Shift.map category patternx,
          body = Shift.map (Shift.Over category) body
        }
    Bind {patternx, variable, thenx} ->
      Bind
        { patternx = Shift.map category patternx,
          variable = Shift.map category variable,
          thenx = Shift.map (Shift.Over category) thenx
        }

class Simplify source where
  simplify :: source Normal Check scope -> Function scope

instance Simplify Semantic.Function where
  simplify = \case
    Semantic.Plain {rightHandSide} -> Plain {plain = RightHandSide.simplify rightHandSide}
    Semantic.Bound {levity = Solved levity, patternx, function} ->
      Bound
        { levity,
          patternx = Pattern.anonymize patternx,
          body = simplify function
        }

instance Simplify Semantic.Lambda where
  simplify = \case
    Semantic.Lambda.Plain {plain} -> Plain {plain = RightHandSide.simplify plain}
    Semantic.Lambda.Bound {levity = Solved levity, parameter, body} ->
      Bound
        { levity,
          patternx = Pattern.anonymize parameter,
          body = simplify body
        }

instance Simplify Semantic.Alternative where
  simplify Semantic.Alternative {parameter, rightHandSide} =
    Bound
      { -- What is matched by a case is given as it is.
        levity = Type.lazy,
        patternx = Pattern.anonymize parameter,
        body =
          Plain
            { plain = RightHandSide.simplify rightHandSide
            }
      }

etaExpandable :: Function scope -> Bool
etaExpandable Plain {} = False
etaExpandable Bound {} = True
etaExpandable Bind {thenx} = etaExpandable thenx

-- |
-- How the next argument is kept, as the pattern for it says.
kept :: Function scope -> Representation
kept = \case
  Plain {} -> Boxed
  Bound {patternx} -> case Statements.solvedType patternx of
    ForallOver {constraints = Value {levity}} -> Representation.ofLevity levity
    _ -> Boxed
  Bind {thenx} -> kept thenx

-- |
-- An alternative of a @\case@, which takes its argument at the levity the
-- function's type says, where an alternative of a @case@ takes what it
-- matches as it is.
givenAt :: Type scope -> Function scope -> Function scope
givenAt levity = \case
  function@Bound {} -> function {levity}
  function -> function

-- |
-- The levity at which the next argument is given, as the function's type
-- says (see 'Core.Tree.Expression.parameterLevity'). It is never one that
-- the patterns before it bind.
parameterLevity :: Function scope -> Type scope
parameterLevity = \case
  Plain {} -> Type.lazy
  Bound {levity} -> levity
  Bind {thenx} -> Shift.map (Shift.Unshift $ error "a levity that a pattern binds") (parameterLevity thenx)

etaExpand :: Function scope -> Function (Scope.SimpleDeclaration ':+ scope)
etaExpand = etaExpand Shift.Shift Term.SimpleDeclaration
  where
    etaExpand :: Shift.Category scope1 scope2 -> Term.Index scope2 -> Function scope1 -> Function scope2
    etaExpand category argument = \case
      Plain {plain} ->
        Plain
          { plain =
              RightHandSide.Call
                { function = Shift.map category plain,
                  argument
                }
          }
      Bound {patternx, body} ->
        Bind
          { patternx = Shift.map category patternx,
            variable = argument,
            thenx = Shift.map (Shift.Over category) body
          }
      Bind {patternx, variable, thenx} ->
        Bind
          { patternx = Shift.map category patternx,
            variable = Shift.map category variable,
            thenx = etaExpand (Shift.Over category) (shift argument) thenx
          }

desugarUnitary :: Function scope -> Statements scope
desugarUnitary = \case
  Plain {plain} -> RightHandSide.desugar plain
  Bind {patternx, variable, thenx} ->
    Statements.bind
      patternx
      variable
      (desugarUnitary thenx)
  Bound {} -> error "desugarUnitary on bound"
