{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A type with a @forall@ in Core: the kinds of the variables it binds,
-- what it requires of them, and the type they are bound in. It is over any
-- tree of types, so that the types of a binding group can share one.
module Core.Tree.Forall where

import qualified Core.Substitute as Substitute
import Core.Tree.Constraints (ConstraintsF (..))
import qualified Core.Tree.Constraints as Constraints
import qualified Core.Tree.Constraint as Constraint (ConstraintF (..))
import Core.Tree.Type (TypeF)
import qualified Core.Tree.Type as Type
import qualified Core.Type.Show as Core (Show (..))
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Kind as Kind
import qualified Data.Vector.Strict as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Data.Void (Void)
import Semantic.Scope (Environment (..), Local)
import qualified Semantic.Scope as Scope
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import qualified Semantic.Index.Type2 as Type2
import Semantic.Stage (Check)
import qualified Semantic.Tree.Scheme as Solved
import qualified Semantic.Tree.TypePattern as Solved.TypePattern

type Forall = ForallOver TypeF Void

type InstanceHeader = ForallOver Instance Void

-- todo: Having `constraints` here makes sense if `result` is a `Type` but it
-- makes less sence for binding groups. The problem is that `constraints` stores
-- levity and you'd normally want that on a per variable basis

data ForallOver typef logical scope = ForallOver
  { -- | The kinds of the variables. The kind of one may name another, as in
    -- @forall (r :: Representation) (a :: TYPE r)@, so they are in the
    -- scope of the variables themselves.
    parameters :: !(Strict.Vector (TypeF logical (Local ':+ scope))),
    constraints :: !(ConstraintsF logical scope),
    -- | What the context says are the same type, @t ~ u@, in terms of
    -- the variables. Unlike a class, an equality needs no evidence: where
    -- the scheme is used the two are made the same, and where something is
    -- checked against it the two are known to be the same.
    equations :: !(Strict.Vector (Equation logical (Local ':+ scope))),
    result :: !(typef logical (Local ':+ scope))
  }

-- |
-- Two types that a context says are the same.
type Equation logical scope = (TypeF logical scope, TypeF logical scope)

-- |
-- An equation with each of its types changed alike.
both :: (TypeF logical scope -> TypeF logical' scope') -> Equation logical scope -> Equation logical' scope'
both change (left, right) = (change left, change right)

instance (Show logical, Core.Show typef) => Scope.Show (ForallOver typef logical) where
  showsPrec = showsPrec

instance (Show logical, Core.Show typef) => Show (ForallOver typef logical scope) where
  showsPrec _ ForallOver {parameters, constraints, equations, result} =
    foldr
      (.)
      id
      [ showString "ForallOver { parameters = ",
        shows parameters,
        showString ", constraints = ",
        shows constraints,
        showString ", equations = ",
        shows equations,
        showString ", result = ",
        Core.showsPrec 0 result,
        showString " }"
      ]

instance (Shift.Functor (typef logical)) => Shift0.Functor (ForallOver typef logical) where
  map = Shift.mapDefault

instance (Shift.Functor (typef logical)) => Shift.Functor (ForallOver typef logical) where
  map category ForallOver {parameters, constraints, equations, result} =
    ForallOver
      { parameters = Shift.map (Shift.Over category) <$> parameters,
        constraints = Shift.map category constraints,
        equations = both (Shift.map (Shift.Over category)) <$> equations,
        result = Shift.map (Shift.Over category) result
      }

instance
  (logical ~ Void, Type.Substitute.Functor typef, Shift.Functor (typef Void)) =>
  Substitute.Functor (ForallOver typef logical)
  where
  map = Type.Substitute.mapDefault

instance (Type.Substitute.Functor typex) => Type.Substitute.Functor (ForallOver typex) where
  map category ForallOver {parameters, constraints, equations, result} =
    ForallOver
      { parameters = Type.Substitute.map (Type.Substitute.over category) <$> parameters,
        constraints = Type.Substitute.map category constraints,
        equations = both (Type.Substitute.map (Type.Substitute.over category)) <$> equations,
        result = Type.Substitute.map (Type.Substitute.over category) result
      }

mono ::
  (Shift0.Functor (typef logical)) =>
  TypeF logical scope ->
  typef logical scope ->
  ForallOver typef logical scope
mono levity result =
  ForallOver
    { parameters = Strict.Vector.empty,
      constraints = Value {levity},
      equations = Strict.Vector.empty,
      result = shift result
    }

-- |
-- Whether two schemes are the same, as types are: with the same variables
-- of the same kinds, requiring the same, of the same type.
equal :: (Eq logical) => ForallOver TypeF logical scope -> ForallOver TypeF logical scope -> Bool
equal scheme1 scheme2 =
  parameters scheme1 == parameters scheme2
    && constraints scheme1 == constraints scheme2
    && equations scheme1 == equations scheme2
    && result scheme1 == result scheme2

-- |
-- The type of a function whose parameter has a scheme. One whose scheme is
-- no more than a lazy type is a plain function. Every other is a
-- 'Type.SchemeFunction', a strict function @!a -> b@ among them: its
-- parameter's scheme is @!a@, a type at the strict levity, so strictness
-- is one of the things a parameter's scheme can say and not a type
-- constructor of its own.
function :: TypeF Void scope -> ForallOver TypeF Void scope -> TypeF Void scope -> TypeF Void scope
function multiplicity scheme@ForallOver {parameters, constraints, equations, result} given
  | null parameters,
    null equations,
    Value {levity = Type.Constructor Type2.Lazy} <- constraints =
      Type.Function multiplicity (Shift.map (Shift.Unshift $ error "a type variable that nothing binds") result) given
  | otherwise = Type.SchemeFunction multiplicity scheme given

-- |
-- A scheme as a type where a type goes. One with no variables of its own
-- that requires nothing is that type.
quantified :: ForallOver TypeF Void scope -> TypeF Void scope
quantified ForallOver {parameters, constraints, equations, result}
  | null parameters,
    null equations,
    Value {} <- constraints =
      Shift.map (Shift.Unshift $ error "a type variable that nothing binds") result
quantified scheme = Type.Quantified scheme {constraints = lazily (constraints scheme)}
  where
    -- What is held where a type goes is held lazily, as a field is.
    lazily = \case
      Value {} -> Value {levity = Type.lazy}
      required -> required

-- |
-- The type of a function given its argument evaluated, @!a -> b@: one whose
-- parameter's scheme is @a@ at the strict levity.
strictFunction :: TypeF logical scope -> TypeF logical scope -> TypeF logical scope -> TypeF logical scope
strictFunction multiplicity parameter given = Type.SchemeFunction multiplicity (mono Type.strict parameter) given

-- |
-- The logical variables of a scheme, wherever they are in it.
logicals :: ForallOver TypeF logical scope -> [logical]
logicals ForallOver {parameters, constraints, equations, result} =
  foldMap Type.logicals parameters
    ++ required
    ++ foldMap (\(left, right) -> Type.logicals left ++ Type.logicals right) equations
    ++ Type.logicals result
  where
    required = case constraints of
      Value {levity} -> Type.logicals levity
      Constraints constraints parameters ->
        foldMap (foldMap Type.logicals . Constraint.arguments) constraints
          ++ foldMap Constraints.parameterLogicals parameters

reinstanciate :: ForallOver typef logical scope -> ForallOver typef logical scope
reinstanciate = \case
  ForallOver {parameters, constraints, equations, result} ->
    ForallOver
      { parameters,
        constraints = case constraints of
          Constraints constraints parameters -> Constraints constraints parameters
          Value {} -> Value {levity = Type.lazy},
        equations,
        result
      }

simplify :: Solved.Scheme position Check scope -> Forall scope
simplify Solved.Scheme {parameters, constraints, result}
  | parameters <- fmap Solved.TypePattern.typex' parameters,
    equations <- Strict.Vector.fromList (Constraints.equalities constraints),
    constraints <- Constraints.simplify constraints,
    result <- Type.simplify result =
      ForallOver
        { parameters,
          constraints,
          equations,
          result
        }

type Map ::
  Kind.Type ->
  ((Kind.Type) -> Environment -> Kind.Type) ->
  ((Kind.Type) -> Environment -> Kind.Type) ->
  Kind.Type
newtype Map logical typef typef' = Map (forall scope. typef logical scope -> typef' logical scope)

map :: Map logical typef typef' -> ForallOver typef logical scope -> ForallOver typef' logical scope
map (Map map) ForallOver {parameters, constraints, equations, result} =
  ForallOver
    { parameters,
      constraints,
      equations,
      result = map result
    }

-- |
-- What an instance's header says once its parameters and what it requires
-- of them are said: the types it is an instance for, in terms of its
-- parameters. That something holds of its parameters is required with
-- evidence, in the constraints of its scheme. That two types are the same,
--
-- > instance (a ~ Int) => C (T a)
--
-- needs none, and is in the equations of its scheme: the instance is one
-- for the type whatever it is given, and where it is used what the type is
-- given is made that type.
type Instance :: Kind.Type -> Environment -> Kind.Type
newtype Instance logical scope = Instance
  { -- | The types it is an instance for, in terms of its parameters.
    types :: Strict.Vector (TypeF logical scope)
  }
  deriving (Show)

instance Shift0.Functor (Instance logical) where
  map = Shift.mapDefault

instance Shift.Functor (Instance logical) where
  map category Instance {types} =
    Instance
      { types = Shift.map category <$> types
      }

instance Type.Substitute.Functor Instance where
  map category Instance {types} =
    Instance
      { types = Type.Substitute.map category <$> types
      }

instance Core.Show Instance where
  showsPrec = showsPrec
