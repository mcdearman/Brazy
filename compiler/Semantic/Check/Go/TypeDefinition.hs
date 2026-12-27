{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The definition of a data type, a type declared with @where@, or a class,
-- checked against its kind into what solving it gives. Once solved, a type
-- declared with @where@ is a data type like any other, some of whose
-- constructors say what type they make.
module Semantic.Check.Go.TypeDefinition where

import Control.Monad.ST (ST)
import Core.Tree.Type ((#), (-#>))
import qualified Core.Tree.Type as Core
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (for_, toList)
import Data.Traversable (for)
import qualified Data.Vector.Strict as Strict.Vector
import Error (superclassEquality)
import Semantic.Check.Context (Context (..))
import Semantic.Check.Binding.Linear (Linearity (..))
import qualified Data.Strict.Maybe as Strict
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Check.Go.Constraint as Constraint
import qualified Semantic.Check.Go.Constraints as Constraints
import qualified Semantic.Check.Go.Constructor as Constructor
import qualified Semantic.Check.Go.Entry as Entry
import qualified Semantic.Check.Go.Type as Type
import qualified Semantic.Check.Temporary.Method as Method
import qualified Semantic.Check.Temporary.Scheme as Scheme (kinded, within)
import qualified Semantic.Check.Temporary.TypePattern as Temporary
import qualified Semantic.Check.Temporary.TypePattern as TypePattern
import qualified Semantic.Index.Local as Local
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope
import Semantic.Shift (shift)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (Inferred))
import qualified Semantic.Tree.Constraint as Asking (Constraint (..))
import qualified Semantic.Tree.Constraints as Semantic (Constraints (..))
import qualified Semantic.Tree.Constructor as Made (Asked (..), Constructor (..), Shape (..))
import qualified Semantic.Tree.Entry as Written (Entry (..))
import qualified Semantic.Tree.StrictnessAnnotation as Held (StrictnessAnnotation (..))
import qualified Semantic.Tree.GADTConstructor as Semantic (GADTConstructor (..))
import qualified Semantic.Tree.Scheme as Semantic (Scheme (..))
import qualified Semantic.Tree.Type as Semantic (Synonym (NoSynonym), Type (..))
import Semantic.Tree.TypeDefinition (TypeDefinition (..))
import Semantic.Tree.TypePattern (TypePattern (..))
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)
import qualified Syntax.Tree.Brand as Brand (Brand (..))

check ::
  Context s scope ->
  Unify.Type s scope ->
  TypeDefinition Resolve scope ->
  ST s (Unify.Solve s (TypeDefinition Check scope))
check context kind = \case
  ADT
    { position,
      brand,
      constructors,
      selectors,
      parameters
    } ->
      do
        parameters <- traverse fresh parameters
        -- A value of a struct is its fields, side by side, and nothing
        -- else, so how it is kept is how they are. That is said once they
        -- are looked at. A value of any other type is boxed.
        representation <- case brand of
          Brand.Struct -> Unify.fresh Core.representation
          _ -> pure Core.boxed
        let kind' = foldr ((-#>) . TypePattern.typex) (Core.represented representation) parameters
        Unify.unify context position kind' kind
        inner <- pure $ TypePattern.augment parameters context
        checked <- traverse (Constructor.check inner) constructors
        let constructors = snd <$> checked
        case brand of
          Brand.Struct ->
            Unify.unify inner position (Type.Substitute.shift representation) $
              foldr beside (Core.constructor Type2.NoFields) (concatMap fst checked)
          _ -> pure ()
        -- A value of a newtype is what it holds, and is boxed as well.
        case brand of
          Brand.Newtype -> for_ (concatMap fst checked) $ Unify.unify inner position Core.typex . Core.represented
          _ -> pure ()
        pure $ do
          parameters <- traverse (TypePattern.solve context) parameters
          constructors <- sequence constructors
          pure ADT {position, brand, parameters, constructors, selectors}
  Class
    { position,
      methods,
      constraints,
      parameter
    } -> do
      parameter <- fresh parameter
      let kind' = TypePattern.typex parameter -#> Core.constraint
      Unify.unify context position kind' kind
      inner <- pure $ TypePattern.augment (Strict.Vector.singleton parameter) context
      for_ constraints $ \case
        Asking.Equality {startPosition} -> superclassEquality startPosition
        Asking.Constraint {} -> pure ()
        Asking.Parameter {} -> error "a parameter in a class's context, which is not parsed"
      constraints <- traverse (Constraint.check inner) constraints
      methods <- traverse (Method.check inner) methods
      pure $ do
        parameter <- TypePattern.solve context parameter
        constraints <- sequence constraints
        methods <- traverse (Method.solve inner) methods
        pure Class {position, parameter, constraints, methods}
  -- Once it is checked, a type declared with @where@ is a type like any
  -- other, some of whose constructors say what type they make.
  GADT {position, brand, parameters, gadtConstructors, selectors} -> do
    parameters <- traverse fresh parameters
    let kind' = foldr ((-#>) . TypePattern.typex) Core.typex parameters
    Unify.unify context position kind' kind
    constructors <- traverse (own context brand) gadtConstructors
    pure $ do
      parameters <- traverse (TypePattern.solve context) parameters
      constructors <- sequence constructors
      pure ADT {position, brand, parameters, constructors, selectors}
  where
    beside field rest = Core.constructor Type2.Fields # field # rest
    fresh TypePattern {name, position} = do
      level <- Unify.fresh Core.universe
      typex <- Unify.fresh (Core.typeWith level)
      pure
        Temporary.TypePattern
          { name,
            kind = Strict.Nothing,
            typex,
            position
          }

-- |
-- A constructor that is given with its whole type:
--
-- > C :: a -> !b -> T a (Maybe b)
--
-- The variables of the type are its own. What comes before the arrows is
-- what it holds, strictly where that is marked, and what the type ends in
-- is the type it makes a value of, which has to be the type being declared
-- applied to arguments. Those arguments are what is new: they are of the
-- constructor's choosing, where a constructor declared the other way always
-- makes the type applied to its parameters.
own ::
  Context s scope ->
  Brand.Brand ->
  Semantic.GADTConstructor Resolve scope ->
  ST s (Unify.Solve s (Made.Constructor Check (Scope.Local ':+ scope)))
own context brand Semantic.GADTConstructor {position, name, syntax, typex} = do
  let Semantic.Scheme {parameters, constraints, result = signature} = typex
  variables <- Scheme.kinded context parameters
  let inner = Scheme.within variables context
      (held, made) = taken signature
  -- What it requires is of two kinds. That something holds of a type is
  -- required with evidence, which a value it makes holds. That two types
  -- are the same needs none.
  let (classes, equalities) = case constraints of
        Semantic.Lazy -> (Semantic.Lazy, [])
        Semantic.Strict -> (Semantic.Strict, [])
        Semantic.Value {levity} -> (Semantic.Value {levity}, [])
        Semantic.Constraints constraints ->
          ( case [constraint | constraint@Asking.Constraint {} <- toList constraints] of
              [] -> Semantic.Lazy
              classes -> Semantic.Constraints (Strict.Vector.fromList classes),
            [(left, right) | Asking.Equality {left, right} <- toList constraints]
          )
  required <- Constraints.check inner classes
  equated <- for equalities $ \(left, right) -> do
    level <- Unify.fresh Core.universe
    kind <- Unify.fresh (Core.typeWith level)
    left <- Type.check inner kind left
    right <- Type.check inner kind right
    pure $ do
      left <- left
      right <- right
      pure (left, right)
  entries <- traverse (Entry.check inner) held
  case brand of
    Brand.Newtype -> for_ entries $ \(representation, _) -> Unify.unify inner position Core.typex (Core.represented representation)
    _ -> pure ()
  made <- Type.check inner Core.typex made
  pure $ do
    required <- required
    equated <- sequence equated
    entries <- traverse snd entries
    made <- made
    pure $
      requiring
        required
        Made.Constructor
          { position,
            name,
            syntax,
            entries = Strict.Vector.fromList entries,
            shape =
              Made.Indexed
                { variables = length variables,
                  asked = Strict.Vector.empty,
                  equated = Strict.Vector.fromList equated,
                  arguments = Strict.Vector.fromList (applied made [])
                }
          }
  where
    -- What a constructor's type says it holds, and what is left. What a
    -- function with a scheme for its parameter is given is held as that
    -- scheme says, as a field written with it would be.
    taken = \case
      Semantic.Function {startPosition, parameter, multiplicity, result} ->
        let (held, made) = taken result
         in (plain startPosition Semantic.Lazy (fielded startPosition multiplicity) parameter : held, made)
      Semantic.StrictFunction {startPosition, parameter, multiplicity, result} ->
        let (held, made) = taken result
         in (plain startPosition Semantic.Strict (fielded startPosition multiplicity) parameter : held, made)
      Semantic.SchemeFunction {startPosition, parameterScheme, multiplicity, result} ->
        let (held, made) = taken result
            strict = case Semantic.constraints parameterScheme of
              Semantic.Value {levity} -> Held.Polymorphic {levity}
              Semantic.Strict -> Held.Strict
              _ -> Held.Lazy
         in (Written.Entry {startPosition, entry = parameterScheme, strict, multiplicity = fielded startPosition multiplicity, representation = Inferred} : held, made)
      made -> ([], made)
    -- The multiplicity of a field is that of its arrow. Where linear names
    -- are counted, an arrow with none written is a plain one, as in GHC:
    -- the field is not linear, and @%1 ->@ makes one that is. Elsewhere
    -- every field is linear.
    fielded startPosition = \case
      Strict.Just multiplicity -> Strict.Just multiplicity
      Strict.Nothing
        | counting ->
            Strict.Just
              Semantic.Constructor
                { startPosition,
                  constructorPosition = startPosition,
                  constructor = Type2.MultiplicityMany,
                  synonym = Semantic.NoSynonym
                }
        | otherwise -> Strict.Nothing
    Context {linearity = Linearity {counting}} = context
    plain startPosition strictness multiplicity parameter =
      Written.Entry
        { startPosition,
          entry =
            Semantic.Scheme
              { startPosition,
                implicit = True,
                parameters = Strict.Vector.empty,
                constraints = Semantic.Lazy,
                result = shift parameter
              },
          strict = case strictness of
            Semantic.Strict -> Held.Strict
            _ -> Held.Lazy,
          multiplicity,
          representation = Inferred
        }
    -- What a type is applied to.
    applied typex arguments = case typex of
      Semantic.Call {function, argument} -> applied function (argument : arguments)
      _ -> arguments

-- |
-- A constructor, with what it requires of its types said the way the rest
-- of it is said: of types in its own variables.
requiring ::
  Semantic.Constraints Position Check scope ->
  Made.Constructor Check (Scope.Local ':+ scope) ->
  Made.Constructor Check (Scope.Local ':+ scope)
requiring required constructor@Made.Constructor {shape} = case shape of
  Made.Ordinary -> constructor
  Made.Indexed {variables, equated, arguments} ->
    constructor {Made.shape = Made.Indexed {variables, asked, equated, arguments}}
  where
    asked = case required of
      Semantic.Lazy -> Strict.Vector.empty
      Semantic.Strict -> Strict.Vector.empty
      Semantic.Value {} -> Strict.Vector.empty
      Semantic.Constraints constraints -> Strict.Vector.fromList (concatMap ask constraints)

-- |
-- What a class constraint asks of a constructor's types. An equality asks
-- for no evidence, and is said apart from these.
ask :: Asking.Constraint Position Check scope -> [Made.Asked Check (Scope.Local ':+ scope)]
ask = \case
  Asking.Constraint {startPosition, classx, head, arguments} ->
    let call function argument = Semantic.Call {startPosition, function, argument}
     in [ Made.Asked
            { classx = shift classx,
              subject = foldl call Semantic.Variable {startPosition, variable = Local.Local head} arguments
            }
        ]
  Asking.Equality {} -> []
  Asking.Parameter {} -> error "a parameter in a constructor's context, which is not parsed"
