-- |
-- Expressions of Core, the small typed language that checked trees are
-- simplified into before "Sequent.FromCore" translates them into the
-- sequent IR. Classes are explicit in it: a method is called with the
-- evidence for its class, and evidence can be held as a value. There are
-- no patterns: a 'Join' holds 'Statements' that match one constructor at a
-- time. Also the simplifying of checked expressions, @do@ blocks and list
-- comprehensions into Core, and helpers that build common expressions.
module Core.Tree.Expression where

import {-# SOURCE #-} qualified Builtin.Applicative as Applicative
import {-# SOURCE #-} qualified Builtin.Eq as Eq
import {-# SOURCE #-} qualified Builtin.Fractional as Fractional
import {-# SOURCE #-} qualified Builtin.Monad as Monad
import {-# SOURCE #-} qualified Builtin.MonadFail as MonadFail
import {-# SOURCE #-} qualified Builtin.Num as Num
import {-# SOURCE #-} qualified Builtin.Ord as Ord
import {-# SOURCE #-} qualified Builtin.Semigroup as Semigroup
import Core.Representation (Representation (Boxed))
import qualified Core.Representation as Representation (strictly)
import qualified Core.Substitute as Substitute
import {-# SOURCE #-} Core.Temporary.Definition (Definition (Definition))
import {-# SOURCE #-} qualified Core.Temporary.Definition as Definition
import Core.Temporary.Function (Function (Bound))
import qualified Core.Temporary.Function as Function
import qualified Core.Temporary.RightHandSide as RightHandSide
import qualified Core.Tree.Class as Class
import {-# SOURCE #-} qualified Core.Tree.Declaration as Declaration
import {-# SOURCE #-} Core.Tree.Declarations (Declarations)
import {-# SOURCE #-} qualified Core.Tree.Declarations as Declarations
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.Evidence (Evidence)
import Core.Tree.Forall (ForallOver (..))
import qualified Core.Tree.Evidence as Evidence
import Core.Tree.Instanciation (Instanciation, StrategyF (..))
import qualified Core.Tree.Instanciation as Instanciation
import Core.Tree.Statements (Statements)
import qualified Core.Tree.Statements as Statements
import Core.Tree.Type (Type)
import qualified Core.Tree.Type as Type
import Core.Tree.TypeLambda (TypeLambda, TypeLambdaOver (..))
import qualified Core.Tree.TypeLambda as TypeLambda
import Data.Foldable (toList)
import qualified Data.Kind
import Data.List.Reverse (List (..))
import qualified Data.List.Reverse as Reverse
import Data.Ratio (denominator, numerator)
import Data.Text (Text, pack)
import qualified Data.Strict.Maybe as Strict (Maybe (..))
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Map as Map
import qualified Data.Vector.Strict as Strict.Vector
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Evidence as Index.Evidence
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Selector as Selector (Index (..))
import qualified Semantic.Index.Term as Term
import qualified Semantic.Index.Type2 as Type2
import Semantic.Layout (Normal)
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope
import Semantic.Shift (Category (Shift), shift)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.CallHead as Semantic (CallHead (..))
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import qualified Semantic.Tree.Declarations as Semantic.Declarations
import qualified Semantic.Tree.Definition as Semantic (Definition)
import qualified Semantic.Tree.Definition as Semantic.Definition (Definition (..))
import Semantic.Tree.Expression (Explicit (Known))
import qualified Semantic.Tree.Expression as Semantic (Expression (..), Field (..))
import qualified Semantic.Tree.Info.Constructor as Semantic (ConstructorInfo (..))
import qualified Semantic.Tree.Info.Constructor as Semantic.ConstructorInfo
import Semantic.Tree.Info.Method (MethodInfo (..))
import qualified Semantic.Tree.Info.Selector as Semantic (Select (..), SelectorInfo (Constrained, ConstrainedDisjoint, ConstrainedNewtype, Disjoint, Uniform))
import qualified Semantic.Tree.Info.Selector as Semantic.Selector
import Semantic.Tree.Info.Update (Update (..))
import qualified Semantic.Tree.Info.Update as Semantic (UpdateInfo (..))
import qualified Semantic.Tree.Info.Update as Semantic.Update
import Semantic.Tree.Pattern (anonymize)
import qualified Semantic.Tree.Pattern as Pattern
import qualified Semantic.Tree.Pattern as Semantic (Pattern)
import qualified Semantic.Tree.RightHandSide as Semantic (RightHandSide)
import qualified Semantic.Tree.Statements as Semantic (Evidence, Statements, Syntax)
import qualified Semantic.Tree.Statements as Semantic.Statements
import qualified Core.Foreign as Foreign
import qualified Syntax.StringLiteral as StringLiteral
import Prelude hiding (compare, fail)

data Expression scope
  = Variable
      { variable :: !(Term.Index scope),
        instanciation :: !(Instanciation scope)
      }
  | Constructor
      { constructor :: !(Constructor.Index scope),
        arguments :: !(Strict.Vector (TypeLambda scope))
      }
  | Selector
      { selector :: !(Selector.Index scope),
        argument :: !(Expression scope),
        instanciation :: !(Instanciation scope)
      }
  | Method
      { method :: !(Method.Index scope),
        evidence :: !(Evidence scope),
        instanciation :: !(Instanciation scope),
        constraintCount :: !Int
      }
  | Integer
      { integer :: !Integer
      }
  | Character
      { character :: !Char
      }
  | -- | A number of an unboxed type.
    Unboxed
      { number :: !Number
      }
  | Let
      { declarations :: !(Declarations (Scope.Declaration ':+ scope)),
        letBody :: !(Expression (Scope.Declaration ':+ scope))
      }
  | Lambda
      { -- | How the parameter is kept.
        representation :: !Representation,
        -- | The levity at which the parameter is given, as the type of the
        -- function says: strict when it is @!a -> b@, and a class's
        -- variable in a default until the default is put in an instance.
        -- Whatever calls a function whose parameter is strict evaluates
        -- what it gives first (see 'apply'), so where this is strict the
        -- parameter is bound to a value and is never forced. A lambda the
        -- compiler makes itself says lazy, which is always safe.
        parameterLevity :: !(Type scope),
        body :: !(Expression (Scope.SimpleDeclaration ':+ scope))
      }
  | Call
      { function :: !(Expression scope),
        argument :: !(Expression scope)
      }
  | -- | A function of the parameters a scheme names, which takes them all at
    -- once (see 'Type2.Parameters'). What is inside takes them one at a
    -- time, as so many lambdas one inside the next, as it was checked; it is
    -- never given them so.
    Uncurried
      { uncurriedCount :: !Int,
        uncurried :: !(Expression scope)
      }
  | -- | A function of the parameters a scheme names, given them all at once.
    -- Where 'together' says so, the function is a use of something whose
    -- scheme requires something and names parameters, as a declaration's
    -- may, and the evidence it is taken with is given in the same call as
    -- the parameters: such a definition is one function of both (see
    -- "Sequent.FromCore"). Otherwise the function is evaluated to a value,
    -- which takes the parameters.
    Saturated
      { saturated :: !(Expression scope),
        given :: !(Strict.Vector (Expression scope)),
        together :: !Bool
      }
  | Join
      { statements :: !(Statements scope)
      }
  | Wrap
      { newtypex :: !(Type2.Index scope),
        wrapped :: !(TypeLambda scope)
      }
  | Unwrap
      { newtypex :: !(Type2.Index scope),
        expression :: !(Expression scope),
        instanciation :: !(Instanciation scope)
      }
  | -- | Evidence as a value, for a constructor to hold.
    Dictionary
      { evidence :: !(Evidence scope)
      }
  | -- | What an action gives when it is run: an action whose state is its
    -- own, so that running it is not seen from outside.
    Run
      { imperative :: !(Expression scope)
      }
  | -- | A definition in @Hazy.Helper@, by its name. Only what the compiler
    -- makes names one: what it derives that the runtime does for it.
    Helper
      { helperName :: !Text
      }
  | -- | A function of C, called as its type says.
    Foreign
      { foreignCall :: !Foreign.Call
      }
  | -- | What a foreign export exports, which C calls as the call says.
    ForeignExport
      { foreignCall :: !Foreign.Call,
        exported :: !(Expression scope)
      }
  | -- | A value of a type with a @forall@ of its own, for a constructor to
    -- hold. If the type requires something, the value is a function of the
    -- evidence for it, as a definition of such a type is.
    Generalized
      { definition :: !(TypeLambda scope)
      }
  deriving (Show)

-- |
-- A number written at an unboxed type: an @Int#@, or a @Double#@.
data Number
  = Whole !Integer
  | Fraction !Rational
  deriving (Show)

instance Scope.Show Expression where
  showsPrec = showsPrec

instance Shift0.Functor Expression where
  map = Shift.mapDefault

instance Shift.Functor Expression where
  map = Substitute.mapDefault

instance Substitute.Functor Expression where
  map category = \case
    Helper {helperName} -> Helper {helperName}
    Foreign {foreignCall} -> Foreign {foreignCall}
    ForeignExport {foreignCall, exported} -> ForeignExport {foreignCall, exported = Substitute.map category exported}
    Variable {variable, instanciation = parameters Instanciation.::<> strategy}
      | parameters <- Substitute.map category <$> parameters,
        strategy <- Substitute.map category strategy,
        Strict.Just term <- Substitute.lookupTerm category variable ->
          let instanciation = case strategy of
                Mono {levity = Type.Constructor Type2.Strict} -> Strict.Vector.empty
                Mono {levity = Type.Constructor Type2.Lazy} -> Strict.Vector.empty
                Mono {levity = Type.Call (Type.Constructor Type2.Kept) _} -> Strict.Vector.empty
                Instanciation instanciation -> instanciation
                _ -> error "instanciation not known during substition"
              category =
                Substitute.SubstituteLocal
                  Shift.Id
                  (Substitute.Types parameters)
                  (Substitute.Evidences instanciation)
           in Substitute.map category term
    Variable {variable, instanciation} ->
      Variable
        { variable = Shift.map (Substitute.general category) variable,
          instanciation = Substitute.map category instanciation
        }
    Selector {selector, argument, instanciation} ->
      Selector
        { selector = Shift.map (Substitute.general category) selector,
          argument = Substitute.map category argument,
          instanciation = Substitute.map category instanciation
        }
    Constructor {constructor, arguments} ->
      Constructor
        { constructor = Shift.map (Substitute.general category) constructor,
          arguments = Substitute.map category <$> arguments
        }
    Method {method, evidence, instanciation, constraintCount} ->
      Method
        { method = Shift.map (Substitute.general category) method,
          evidence = Substitute.map category evidence,
          instanciation = Substitute.map category instanciation,
          constraintCount
        }
    Integer {integer} ->
      Integer
        { integer
        }
    Character {character} ->
      Character
        { character
        }
    Unboxed {number} -> Unboxed {number}
    Let {declarations, letBody} ->
      Let
        { declarations = Substitute.map (Substitute.over category) declarations,
          letBody = Substitute.map (Substitute.over category) letBody
        }
    Lambda {representation, parameterLevity, body} ->
      Lambda
        { representation,
          parameterLevity = Substitute.map category parameterLevity,
          body = Substitute.map (Substitute.over category) body
        }
    Call {function, argument} ->
      Call
        { function = Substitute.map category function,
          argument = Substitute.map category argument
        }
    Uncurried {uncurriedCount, uncurried} ->
      Uncurried
        { uncurriedCount,
          uncurried = Substitute.map category uncurried
        }
    Saturated {saturated, given, together} ->
      Saturated
        { saturated = Substitute.map category saturated,
          given = Substitute.map category <$> given,
          together
        }
    Join {statements} ->
      Join
        { statements = Substitute.map category statements
        }
    Wrap {newtypex, wrapped} ->
      Wrap
        { newtypex = Shift.map (Substitute.general category) newtypex,
          wrapped = Substitute.map category wrapped
        }
    Unwrap {newtypex, expression, instanciation} ->
      Unwrap
        { newtypex = Shift.map (Substitute.general category) newtypex,
          expression = Substitute.map category expression,
          instanciation = Substitute.map category instanciation
        }
    Dictionary {evidence} ->
      Dictionary
        { evidence = Substitute.map category evidence
        }
    Generalized {definition} ->
      Generalized
        { definition = Substitute.map category definition
        }
    Run {imperative} ->
      Run
        { imperative = Substitute.map category imperative
        }

monoVariable :: Type scope -> Term.Index scope -> Expression scope
monoVariable levity variable =
  Variable
    { variable,
      instanciation = Strict.Vector.empty Instanciation.::<> Instanciation.Mono {levity}
    }

bindingVariable :: Type scope -> Expression (Scope.SimpleDeclaration ':+ scope)
bindingVariable levity = monoVariable (shift levity) $ Term.SimpleDeclaration

lambdaVariable :: Expression (Scope.SimpleDeclaration ':+ scopes)
lambdaVariable = bindingVariable Type.lazy

patternVariable :: Type scope -> Expression (Scope.Pattern ':+ scope)
patternVariable levity = monoVariable (shift levity) $ Term.Pattern Term.At

patternVariableAt :: Type scope -> Int -> Expression (Scope.SimplePattern ':+ scope)
patternVariableAt levity index = monoVariable (shift levity) $ Term.SimplePattern index

patternVariableAt' :: Type scope -> Int -> Expression (Scope.Pattern ':+ scope)
patternVariableAt' levity index = monoVariable (shift levity) $ Term.Pattern $ Term.Select index Term.At

character_ :: Char -> Expression scope
character_ character = Character {character}

join_ :: Statements scope -> Expression scope
join_ statements = Join {statements}

unwrap :: Type2.Index scope -> Expression scope -> Expression scope
unwrap newtypex expression =
  Unwrap
    { newtypex,
      expression,
      instanciation = Instanciation.monoStrict
    }

nil :: Expression scope
nil =
  Constructor
    { constructor = Constructor.nil,
      arguments = Strict.Vector.empty
    }

cons :: Expression scope -> Expression scope -> Expression scope
cons head tail =
  Constructor
    { constructor = Constructor.cons,
      arguments =
        Strict.Vector.fromList
          [ TypeLambda.monoLazy head,
            TypeLambda.monoLazy tail
          ]
    }

singleton :: Expression scope -> Expression scope
singleton element = cons element nil

eqChar :: Expression scope -> Expression scope -> Expression scope
eqChar =
  eq
    Evidence.Variable
      { variable = Index.Evidence.Direct Type2.Eq Type2.Char,
        instanciation = Instanciation.monoLazy
      }

eq :: Evidence scope -> Expression scope -> Expression scope -> Expression scope
eq evidence left right =
  Method
    { method = Method.equal,
      evidence,
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Eq.definition
    }
    `call` left
    `call` right

lessThenEqual :: Evidence scope -> Expression scope -> Expression scope -> Expression scope
lessThenEqual evidence left right =
  Method
    { method = Method.lessThenEqual,
      evidence,
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Ord.definition
    }
    `call` left
    `call` right

lessThenEqualInt :: Expression scope -> Expression scope -> Expression scope
lessThenEqualInt =
  lessThenEqual
    Evidence.Variable
      { variable = Index.Evidence.Direct Type2.Ord Type2.Int,
        instanciation = Instanciation.monoLazy
      }

compare :: Evidence scope -> Expression scope -> Expression scope -> Expression scope
compare evidence left right =
  Method
    { method = Method.compare,
      evidence,
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Ord.definition
    }
    `call` left
    `call` right

compareInt :: Expression scope -> Expression scope -> Expression scope
compareInt =
  compare
    Evidence.Variable
      { variable = Index.Evidence.Direct Type2.Ord Type2.Int,
        instanciation = Instanciation.monoLazy
      }

orderingEqual :: Expression scope
orderingEqual =
  Constructor
    { constructor = Constructor.eq,
      arguments = Strict.Vector.empty
    }

orderingCombine :: Expression scope -> Expression scope -> Expression scope
orderingCombine left right =
  Method
    { method = Method.combine,
      evidence =
        Evidence.Variable
          { variable = Index.Evidence.Direct Type2.Semigroup Type2.Ordering,
            instanciation = Instanciation.monoLazy
          },
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Semigroup.definition
    }
    `call` left
    `call` right

minBound, maxBound :: Evidence scope -> Expression scope
minBound evidence =
  Method
    { method = Method.minBound,
      evidence,
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Eq.definition
    }
maxBound evidence =
  Method
    { method = Method.maxBound,
      evidence,
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Eq.definition
    }

purex :: Evidence scope -> Type scope -> Expression scope -> Expression scope
purex evidence pureType value =
  Method
    { method = Method.pure,
      evidence,
      instanciation = Instanciation.monoLazyWith [pureType],
      constraintCount = Class.info Applicative.definition
    }
    `call` value

run ::
  Evidence scope ->
  Type scope ->
  Type scope ->
  Expression scope ->
  Expression scope ->
  Expression scope
run evidence ignoreType thenType ignore thenx =
  Method
    { method = Method.thenx,
      evidence,
      instanciation = Instanciation.monoLazyWith [ignoreType, thenType],
      constraintCount = Class.info Monad.definition
    }
    `call` ignore
    `call` thenx

bind ::
  Evidence scope ->
  Type scope ->
  Type scope ->
  Expression scope ->
  Expression scope ->
  Expression scope
bind evidence argumentType afterType input output =
  Method
    { method = Method.bind,
      evidence,
      instanciation = Instanciation.monoLazyWith [argumentType, afterType],
      constraintCount = Class.info Monad.definition
    }
    `call` input
    `call` output

failx :: Evidence scope -> Type scope -> Expression scope
failx evidence abortType =
  Method
    { method = Method.fail,
      evidence,
      instanciation = Instanciation.monoLazyWith [abortType],
      constraintCount = Class.info MonadFail.definition
    }
    `call` nil

-- |
-- Whether a value of an unboxed type is a number. "Hazy.Helper" has a
-- function for each type.
eqWhole :: Expression scope -> Integer -> Expression scope
eqWhole left integer = Helper {helperName = pack "equalInt#"} `call` left `call` Unboxed {number = Whole integer}

eqFraction :: Expression scope -> Rational -> Expression scope
eqFraction left fraction = Helper {helperName = pack "equalDouble#"} `call` left `call` Unboxed {number = Fraction fraction}

int :: Int -> Expression scope
int int =
  integer_
    (toInteger int)
    Evidence.Variable
      { variable = Index.Evidence.Direct Type2.Num Type2.Int,
        instanciation = Instanciation.monoLazy
      }

integer_ :: Integer -> Evidence scope -> Expression scope
integer_ integer evidence =
  Call
    { function =
        Method
          { method = Method.fromInteger,
            evidence,
            instanciation = Instanciation.monoLazy,
            constraintCount = Class.info Num.definition
          },
      argument = Integer {integer}
    }

float_ :: Rational -> Evidence scope -> Expression scope
float_ float evidence =
  Call
    { function =
        Method
          { method = Method.fromRational,
            evidence,
            instanciation = Instanciation.monoLazy,
            constraintCount = Class.info Fractional.definition
          },
      argument =
        Constructor
          { constructor = Constructor.makeRatio,
            arguments =
              Strict.Vector.fromList
                [ TypeLambda.monoStrict Integer {integer = numerator float},
                  TypeLambda.monoStrict Integer {integer = denominator float}
                ]
          }
    }

bool :: Bool -> Expression scope
bool value =
  Constructor
    { constructor = if value then Constructor.true else Constructor.false,
      arguments = Strict.Vector.empty
    }

true :: Expression scope
true = bool True

false :: Expression scope
false = bool False

infixr 3 &&

(&&) :: Expression scope -> Expression scope -> Expression scope
left && right = ifx left right false

infixr 2 ||

(||) :: Expression scope -> Expression scope -> Expression scope
left || right = ifx left true right

guard :: Statements scope -> Expression scope -> Expression scope
guard left done =
  Join
    Statements.Branch
      { left,
        right = Statements.Done {done}
      }

ifx :: Expression scope -> Expression scope -> Expression scope -> Expression scope
ifx condition thenx = guard (Statements.ifx condition thenx)

-- |
-- A function of something boxed.
lambda :: Expression (Scope.SimpleDeclaration ':+ scope) -> Expression scope
lambda body = Lambda {representation = Boxed, parameterLevity = Type.lazy, body}

infixl 9 `call`

call :: Expression scope -> Expression scope -> Expression scope
call function argument = Call {function, argument}

class Simplify source where
  simplify :: source Normal Check scope -> Expression scope

-- |
-- A function called with what it is given. What it is given evaluated, as
-- a function of type @!a -> b@ is, is evaluated first, and the function is
-- given the value.
apply :: Expression scope -> Semantic.Expression Normal Check scope -> Expression scope
apply function = \case
  Semantic.Evaluated {representation, evaluated} -> evaluating representation function (simplify evaluated)
  -- At a levity that is a variable, what is given is named by a local
  -- definition at that levity, which is evaluated where it is named if the
  -- levity turns out to be strict, as a strict local definition is.
  Semantic.EvaluatedAt {scheme = scheme@ForallOver {constraints = Value {levity}}, evaluated} ->
    Let
      { declarations =
          Declarations.single (Declaration.made (shift (TypeLambda.mono levity (simplify evaluated))) (shift scheme)),
        letBody =
          Call
            { function = shift function,
              argument = monoVariable (shift levity) (Term.Declaration 0)
            }
      }
  Semantic.EvaluatedAt {} -> error "a scheme that requires something is given as a function of its evidence"
  argument -> Call {function, argument = simplify argument}

-- |
-- A function called with a value it is given evaluated. What the function
-- was given evaluated before is evaluated before this, so that what a
-- function of several such arguments is given is evaluated from the left,
-- as it is written.
evaluating :: Representation -> Expression scope -> Expression scope -> Expression scope
evaluating representation function argument = case function of
  Join {statements = Statements.LetStrict {representation = kept, forced, body = Statements.Done {done}}} ->
    Join
      { statements =
          Statements.LetStrict
            { representation = kept,
              forced,
              body = Statements.Done {done = evaluating representation done (shift argument)}
            }
      }
  _ ->
    Join
      { statements =
          Statements.LetStrict
            { representation,
              forced = argument,
              body =
                Statements.Done
                  { done =
                      Call
                        { function = shift function,
                          argument = monoVariable (Representation.strictly representation) Term.SimpleDeclaration
                        }
                  }
            }
      }

instance (Functor arguments, Foldable arguments) => Simplify (Semantic.CallHead arguments) where
  simplify = \case
    Semantic.Variable {variable, instanciation = Solved instanciation, arguments} ->
      foldl
        apply
        Variable
          { variable,
            instanciation
          }
        arguments
    Semantic.Selector {selector, selectorInfo = Solved selectorInfo, arguments} ->
      case toList arguments of
        [] ->
          Lambda
            { representation = Semantic.Selector.from selectorInfo,
              parameterLevity = Type.lazy,
              body = simplifySelector (shift selector) (shift selectorInfo) lambdaVariable
            }
        (argument : arguments) ->
          foldl
            apply
            (simplifySelector selector selectorInfo (simplify argument))
            arguments
    Semantic.Method
      { method,
        evidence = Solved evidence,
        instanciation = Solved instanciation,
        methodInfo = Solved MethodInfo {constraintCount},
        arguments
      } ->
        foldl
          apply
          Method
            { method,
              evidence,
              instanciation,
              constraintCount
            }
          arguments
    Semantic.Constructor {constructor, constructorInfo = Solved constructorInfo, arguments}
      | Semantic.ConstructorInfo.entryCount constructorInfo == length arguments ->
          simplifyConstructorExact
            constructor
            constructorInfo
            (Strict.Vector.fromList $ toList $ fmap simplify arguments)
      | otherwise ->
          simplifyConstructor
            constructor
            constructorInfo
            (length arguments)
            (Reverse.fromList $ toList $ fmap simplify arguments)

instance Simplify Semantic.Definition where
  simplify = \case
    -- Equations that take a scheme's parameters are a function that takes
    -- them all at once. What is inside takes them one at a time, as the
    -- equations are written.
    Semantic.Definition.Uncurried {uncurriedCount, clauses} ->
      Uncurried {uncurriedCount, uncurried = simplify clauses}
    definition -> Definition.desugar (Definition.simplify definition)

-- |
-- A function of the parameters a scheme names, given them all at once. What
-- it is given evaluated, as a parameter of scheme @!a@ is, is evaluated
-- first, from the left, as the arguments of a function of several such
-- parameters are, and it is given the values. The evidence of a use of
-- something whose scheme requires something goes with the parameters (see
-- 'Saturated').
saturating :: Expression scope -> [Semantic.Expression Normal Check scope] -> Expression scope
saturating function arguments = build function [] (map argument arguments)
  where
    together = case function of
      Variable {instanciation = _ Instanciation.::<> Instanciation {}} -> True
      Method {instanciation = _ Instanciation.::<> Instanciation {}} -> True
      _ -> False
    argument = \case
      Semantic.Evaluated {representation, evaluated} -> (Just representation, simplify evaluated)
      Semantic.EvaluatedAt {} -> error "a scheme's parameter at a levity that is a variable"
      given -> (Nothing, simplify given)
    build :: Expression scope' -> [Expression scope'] -> [(Maybe Representation, Expression scope')] -> Expression scope'
    build function done = \case
      [] -> Saturated {saturated = function, given = Strict.Vector.fromList (reverse done), together}
      (Nothing, given) : rest -> build function (given : done) rest
      (Just representation, forced) : rest ->
        Join
          { statements =
              Statements.LetStrict
                { representation,
                  forced,
                  body =
                    Statements.Done
                      { done =
                          build
                            (shift function)
                            (monoVariable (Representation.strictly representation) Term.SimpleDeclaration : map shift done)
                            [(kept, shift given) | (kept, given) <- rest]
                      }
                }
          }

instance Simplify Semantic.RightHandSide where
  simplify rightHandSide =
    Join
      { statements =
          RightHandSide.desugar $ RightHandSide.simplify rightHandSide
      }

type Proxy :: Semantic.Syntax -> Data.Kind.Type
data Proxy syntax = Proxy

class Monadic syntax where
  simplifyRun ::
    Semantic.Evidence syntax scope ->
    Expression scope ->
    Expression scope ->
    Expression scope
  simplifyBind ::
    Semantic.Evidence syntax scope ->
    Bool ->
    Expression scope ->
    Semantic.Pattern () Check scope ->
    Expression (Scope.Pattern ':+ scope) ->
    Expression scope
  simplifyPure :: Proxy syntax -> Expression scope -> Expression scope

instance Monadic 'Semantic.Statements.Do where
  simplifyRun (Semantic.Statements.Monad evidence effectType afterType) =
    run evidence effectType afterType
  simplifyBind
    (Semantic.Statements.Monad evidence effectType afterType)
    fail
    action
    patternx
    result =
      let check = Statements.bind (shift patternx) Term.SimpleDeclaration done
            where
              done = Statements.Done {done = (Shift.map (Shift.Over Shift) result)}
          abort = Statements.Done {done = failx (shift evidence) (shift afterType)}
          statements
            | fail = check <> abort
            | otherwise = check
          lambda = Lambda {representation = Boxed, parameterLevity = Type.lazy, body = Join {statements}}
          monadEvidence
            | fail = Evidence.Super {base = evidence, index = 0}
            | otherwise = evidence
       in bind monadEvidence effectType afterType action lambda
  simplifyPure _ = id

instance Monadic 'Semantic.Statements.Comprehension where
  simplifyRun Semantic.Statements.List {} check thenx = ifx check thenx nil
  simplifyBind
    (Semantic.Statements.List effectType afterType)
    fail
    action
    patternx
    result =
      let evidence = Evidence.Variable {variable, instanciation}
            where
              variable = Index.Evidence.Direct Type2.Monad Type2.List
              instanciation = Instanciation.monoLazy
          check = Statements.bind (shift patternx) Term.SimpleDeclaration done
            where
              done = Statements.Done {done = (Shift.map (Shift.Over Shift) result)}
          abort = Statements.Done {done = nil}
          statements
            | fail = check <> abort
            | otherwise = check
          lambda = Lambda {representation = Boxed, parameterLevity = Type.lazy, body = Join {statements}}
       in bind evidence effectType afterType action lambda
  simplifyPure _ = singleton

instance (Monadic syntax) => Simplify (Semantic.Statements syntax) where
  simplify = \case
    Semantic.Statements.Done {done} -> simplifyPure (Proxy :: Proxy syntax) (simplify done)
    Semantic.Statements.Let {declarations = Semantic.Declarations.Local declarations, body} ->
      Let
        { declarations = Declarations.local declarations,
          letBody = simplify body
        }
    Semantic.Statements.Run {evidence = Solved evidence, effect, after} ->
      simplifyRun evidence (simplify effect) (simplify after)
    Semantic.Statements.Bind {patternx, evidence = Solved evidence, fail, effect, thenx} ->
      simplifyBind evidence fail (simplify effect) (anonymize patternx) (simplify thenx)

-- |
-- A list comprehension, as GHC makes one: the list is made by @build@,
-- given what puts an element before the rest and what comes after the last,
-- so that what goes through it can be given the elements instead. A
-- generator goes through its list with @listFoldr@, its pattern matched
-- against each element, and an element it does not match is skipped; a
-- guard goes on or skips to the rest; and what is made is put before the
-- rest. Made through the list monad instead, each element was put in a list
-- of one, or of none, which was then gone through.
comprehension :: Semantic.Statements 'Semantic.Statements.Comprehension Normal Check scope -> Expression scope
comprehension statements =
  helper "build"
    `call` Lambda
      { representation = Boxed,
        parameterLevity = Type.lazy,
        body =
          Lambda
            { representation = Boxed,
              parameterLevity = Type.lazy,
              body = made (shift (shift statements)) (shift lambdaVariable) lambdaVariable
            }
      }
  where
    helper name = Helper {helperName = pack name}
    wildcard =
      Pattern.Wildcard
        { startPosition = (),
          typex = Solved (Pattern.levityOnly Type.lazy),
          names = Map.empty,
          forced = False
        }
    -- What a comprehension makes, given what puts an element before the
    -- rest and what comes after it.
    made ::
      Semantic.Statements 'Semantic.Statements.Comprehension Normal Check scope' ->
      Expression scope' ->
      Expression scope' ->
      Expression scope'
    made statements before after = case statements of
      Semantic.Statements.Done {done} -> before `call` simplify done `call` after
      Semantic.Statements.Run {effect, after = rest} -> ifx (simplify effect) (made rest before after) after
      Semantic.Statements.Let {declarations = Semantic.Declarations.Local declarations, body} ->
        Let
          { declarations = Declarations.local declarations,
            letBody = made body (shift before) (shift after)
          }
      Semantic.Statements.Bind {patternx, effect, thenx, fail} ->
        helper "listFoldr" `call` each `call` after `call` simplify effect
        where
          -- Given an element and what comes after it: what the rest of the
          -- comprehension makes of the element, if it matches, put before
          -- that, and that alone if it does not.
          each =
            Definition.desugar $
              if fail
                then Definition.Alternative {definition = matched, alternative = Definition {definition = skipped}}
                else Definition {definition = matched}
          matched =
            Bound
              { levity = Type.lazy,
                patternx = Pattern.anonymize patternx,
                body =
                  Bound
                    { levity = Type.lazy,
                      patternx = wildcard,
                      body =
                        Function.Plain
                          { plain =
                              RightHandSide.Done
                                { done = made (shift thenx) (shift (shift before)) (patternVariable Type.lazy)
                                }
                          }
                    }
              }
          skipped =
            Bound
              { levity = Type.lazy,
                patternx = wildcard,
                body =
                  Bound
                    { levity = Type.lazy,
                      patternx = wildcard,
                      body = Function.Plain {plain = RightHandSide.Done {done = patternVariable Type.lazy}}
                    }
              }

simplifyConstructor ::
  Constructor.Index scope ->
  Semantic.ConstructorInfo scope ->
  Int ->
  List (Expression scope) ->
  Expression scope
simplifyConstructor constructor info argumentCount arguments
  | Semantic.ConstructorInfo.entryCount info > argumentCount =
      Lambda
        { representation = Semantic.ConstructorInfo.kept info argumentCount,
          parameterLevity = Type.lazy,
          body =
            simplifyConstructor
              (shift constructor)
              (shift info)
              (argumentCount + 1)
              (fmap shift arguments :> lambdaVariable)
        }
simplifyConstructor constructor info argumentCount arguments
  | arguments <- Strict.Vector.fromListN argumentCount (toList arguments) =
      simplifyConstructorExact constructor info arguments

simplifyConstructorExact ::
  Constructor.Index scope ->
  Semantic.ConstructorInfo scope ->
  Strict.Vector (Expression scope) ->
  Expression scope
simplifyConstructorExact constructor Semantic.ConstructorInfo {levities} arguments =
  Constructor
    { constructor,
      arguments = Strict.Vector.zipWith TypeLambda.mono levities arguments
    }

-- What the constructor requires of its types is held after everything
-- else, as evidence.
simplifyConstructorExact constructor Semantic.ConstructorInfo.Holding {levities, held} arguments =
  Constructor
    { constructor,
      arguments = Strict.Vector.zipWith TypeLambda.mono levities (arguments <> fmap dictionary held)
    }
  where
    dictionary evidence = Dictionary {evidence}
simplifyConstructorExact Constructor.Index {typeIndex} Semantic.ConstructorInfo.Newtype arguments =
  Wrap
    { newtypex = typeIndex,
      wrapped = TypeLambda.monoStrict $ Strict.Vector.head arguments
    }

simplifySelector ::
  Selector.Index scope ->
  Semantic.SelectorInfo scope ->
  Expression scope ->
  Expression scope
simplifySelector Selector.Index {typeIndex} Semantic.Selector.Newtype argument =
  Unwrap
    { newtypex = typeIndex,
      expression = argument,
      instanciation = Instanciation.monoStrict
    }
simplifySelector Selector.Index {typeIndex} Semantic.ConstrainedNewtype {instanciation} argument =
  Unwrap
    { newtypex = typeIndex,
      expression = argument,
      instanciation
    }
simplifySelector selector Semantic.Constrained {instanciation} argument =
  Selector
    { selector,
      argument,
      instanciation
    }
simplifySelector selector Semantic.Uniform {levity} argument =
  Selector
    { selector,
      argument,
      instanciation = Strict.Vector.empty Instanciation.::<> Instanciation.Mono {levity}
    }
simplifySelector index Semantic.Disjoint {select} argument = disjoint index select Nothing argument
simplifySelector index Semantic.ConstrainedDisjoint {select, instanciation} argument =
  disjoint index select (Just instanciation) argument

-- |
-- A field selected from whichever constructor holds it. One whose scheme
-- requires something is taken with the evidence for it.
disjoint ::
  Selector.Index scope ->
  Strict.Vector (Semantic.Select scope) ->
  Maybe (Instanciation scope) ->
  Expression scope ->
  Expression scope
disjoint Selector.Index {typeIndex} select taken argument =
  Join {statements = mconcat statements}
  where
    generate index select =
      Statements.Bind
        { constructor = Constructor.Index {typeIndex, constructorIndex = index},
          -- Only what is selected is used, and it is held as its use says.
          levities = case select of
            Semantic.Select {entryCount, specificLevity, selection} ->
              Strict.Vector.generate entryCount $ \index ->
                if index == selection then specificLevity else Type.lazy
            Semantic.Bottom {entryCount} -> Strict.Vector.replicate entryCount Type.lazy,
          check = argument,
          thenx = case select of
            Semantic.Select {specificLevity, selection} ->
              Statements.Done
                { done = case taken of
                    Nothing -> monoVariable (shift specificLevity) $ Term.SimplePattern selection
                    Just instanciation ->
                      Variable {variable = Term.SimplePattern selection, instanciation = shift instanciation}
                }
            Semantic.Bottom {} -> Statements.Bottom
        }
    statements = zipWith generate [0 ..] $ toList select

instance Simplify Semantic.Expression where
  simplify = \case
    Semantic.CallHead {callHead} -> simplify callHead
    Semantic.Call {function, argument} -> apply (simplify function) argument
    Semantic.Saturated {saturated, saturatedArguments} -> saturating (simplify saturated) (toList saturatedArguments)
    Semantic.Uncurried {uncurriedCount, uncurried} -> Uncurried {uncurriedCount, uncurried = simplify uncurried}
    Semantic.Record {constructor, constructorInfo = Solved constructorInfo, fields} ->
      simplifyConstructorExact constructor constructorInfo arguments
      where
        entryCount = Semantic.ConstructorInfo.entryCount constructorInfo
        arguments = Strict.Vector.generate entryCount $ \index' ->
          case [ field
               | Semantic.Field
                   { index,
                     field
                   } <-
                   toList fields,
                 index == index'
               ] of
            [] -> Join {statements = Statements.Bottom}
            fields -> simplify $ last fields
    Semantic.Update
      { base,
        updateType,
        updates,
        updateInfo = Solved updateInfo,
        permissive
      } -> case updateInfo of
        Semantic.Update.Newtype ->
          Wrap
            { newtypex = updateType,
              wrapped = case Strict.Vector.last updates of
                Semantic.Field {field} -> TypeLambda.monoStrict $ simplify field
            }
        Semantic.Updates {updates = updateInfo} ->
          apply
            Lambda
              { representation = case base of
                  Semantic.Evaluated {representation} -> representation
                  _ -> Boxed,
                parameterLevity = Type.lazy,
                body =
                  Join
                    { statements = foldr1 (<>) $ Strict.Vector.imap update updateInfo
                    }
              }
            base
        where
          update constructorIndex Update {levities, selectorIndexes} =
            Statements.Bind
              { constructor,
                levities = shift <$> levities,
                check = lambdaVariable,
                thenx =
                  Statements.Done
                    { done =
                        if
                          | not permissive, any illegal updates -> Join {statements = Statements.Bottom}
                          | otherwise ->
                              Constructor
                                { constructor = shift constructor,
                                  arguments = Strict.Vector.imap generate selectorIndexes
                                }
                    }
              }
            where
              illegal Semantic.Field {index} = Strict.Just index `notElem` selectorIndexes
              generate index selectorIndex =
                case [ shift $ shift $ simplify field
                     | Semantic.Field {index, field} <- toList updates,
                       selectorIndex == Strict.Just index
                     ] of
                  [] -> TypeLambda.mono levity $ monoVariable levity (Term.SimplePattern index)
                  expressions -> TypeLambda.mono levity $ last expressions
                where
                  levity = shift $ shift $ levities Strict.Vector.! index
              constructor =
                Constructor.Index
                  { typeIndex = shift updateType,
                    constructorIndex
                  }
    Semantic.Integer {integer, unboxed = True} -> Unboxed {number = Whole integer}
    Semantic.Float {float, unboxed = True} -> Unboxed {number = Fraction float}
    Semantic.Integer {integer, evidence = Solved evidence} -> integer_ integer evidence
    Semantic.Float {float, evidence = Solved evidence} -> float_ float evidence
    Semantic.Tuple {elements} ->
      Constructor
        { constructor = Constructor.tuple (length elements),
          arguments = Strict.Vector.map argument elements
        }
      where
        argument element = TypeLambda.monoLazy (simplify element)
    Semantic.List {items} ->
      foldr (cons . simplify) nil items
    Semantic.Comprehension {statements} -> comprehension statements
    Semantic.Let {declarations = Semantic.Declarations.Local declarations, letBody} ->
      Let
        { declarations = Declarations.local declarations,
          letBody = simplify letBody
        }
    Semantic.If {condition, thenx, elsex} ->
      ifx (simplify condition) (simplify thenx) (simplify elsex)
    -- A case with no alternatives still evaluates what it is a case of, and
    -- whatever that does is what the case does: there is nothing it could be.
    -- It is matched against a constructor only so as to be evaluated.
    Semantic.Case {scrutinee, cases}
      | null cases, Semantic.Evaluated {representation, evaluated} <- scrutinee ->
          Join
            { statements =
                Statements.LetStrict {representation, forced = simplify evaluated, body = Statements.Bottom}
            }
      | null cases ->
          Join
            { statements = Statements.letBind Statements.true (TypeLambda.monoStrict $ simplify scrutinee) Statements.Bottom
            }
      | otherwise ->
          apply
            ( Definition.desugar $
                foldr1 (<>) (Definition . Function.simplify <$> toList cases)
            )
            scrutinee
    Semantic.LambdaCase {levity = Solved levity, cases}
      | null cases ->
          Lambda
            { representation = Boxed,
              parameterLevity = levity,
              body =
                Join
                  { statements = Statements.letBind Statements.true (TypeLambda.monoStrict lambdaVariable) Statements.Bottom
                  }
            }
      | otherwise ->
          Definition.desugar $
            foldr1 (<>) (Definition . Function.givenAt levity . Function.simplify <$> toList cases)
    Semantic.Lambda {levity = Solved levity, parameter, body} ->
      let definition =
            Bound
              { levity,
                patternx = Pattern.anonymize parameter,
                body = Function.simplify body
              }
       in Definition.desugar Definition {definition}
    Semantic.MultiwayIf {branches} ->
      Join {statements = foldr1 (<>) (Statements.simplify <$> branches)}
    Semantic.Character {character} ->
      Character {character}
    Semantic.String {string} ->
      foldr (cons . Character) nil (StringLiteral.unpack string)
    Semantic.Do {dox} -> simplify dox
    Semantic.RunST {imperative} -> Run {imperative = simplify imperative}
    Semantic.RunSTAlone {} -> error "runST with no action is checked away"
    Semantic.Wrap {} -> error "an anonymous newtype is checked away"
    -- Away from a call, what is to be evaluated first is only what it is.
    Semantic.Evaluated {evaluated} -> simplify evaluated
    Semantic.EvaluatedAt {evaluated} -> simplify evaluated
    Semantic.Generalized {expression = Known TypeLambdaOver {parameters, constraints, result}} ->
      Generalized
        { definition =
            TypeLambdaOver
              { parameters,
                constraints,
                result = simplify result
              }
        }
    -- An annotation with no variables of its own that requires nothing only
    -- says what type the expression has.
    Semantic.Annotation {expression = Known TypeLambdaOver {parameters, constraints = Value {}, result}}
      | null parameters -> Shift.map (Shift.Unshift $ error "a type variable that nothing binds") (simplify result)
    Semantic.Annotation {expression = Known expression, annotation, instanciation = Solved instanciation} ->
      Let
        { declarations = Declarations.single $ shift $ Declaration.annotation expression annotation,
          letBody =
            Variable
              { variable = Term.Declaration 0,
                instanciation = shift instanciation
              }
        }
    Semantic.RightSection {left, right} -> do
      Lambda
        { representation = Boxed,
          parameterLevity = Type.lazy,
          body =
            Call
              { function =
                  Call
                    { function = shift $ simplify left,
                      argument = lambdaVariable
                    },
                argument = shift $ simplify right
              }
        }
    Semantic.LeftSection {operator, operand} ->
      Call
        { function =
            Lambda
              { representation = Boxed,
                parameterLevity = Type.lazy,
                body =
                  Lambda
                    { representation = Boxed,
                      parameterLevity = Type.lazy,
                      body =
                        Call
                          { function =
                              Call
                                { function = shift $ shift $ simplify operator,
                                  argument = shift lambdaVariable
                                },
                            argument = lambdaVariable
                          }
                    }
              },
          argument = simplify operand
        }
    Semantic.Negate {evidence = Solved evidence, negative} ->
      Call
        { function =
            Method
              { method = Method.negate,
                evidence,
                instanciation = Instanciation.monoLazy,
                constraintCount = Class.info Num.definition
              },
          argument = simplify negative
        }
    where
      cons head tail =
        Constructor
          { constructor = Constructor.cons,
            arguments =
              Strict.Vector.fromList
                [ TypeLambda.monoLazy head,
                  TypeLambda.monoLazy tail
                ]
          }
      nil =
        Constructor
          { constructor = Constructor.nil,
            arguments = Strict.Vector.empty
          }

{-# UnorderedRecords Variable, Constructor, Selector, Method, Integer, Let, Lambda, Call, Uncurried, Saturated, Wrap, Unwrap, ForeignExport #-}
