{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- Subsumption, as in "Practical type inference for arbitrary-rank types"
-- (Peyton Jones, Vytiniotis, Weirich and Shields): where an expression is
-- found to have one type and is wanted at another, it may still be used if
-- its type is at least as general, and what makes it into a value of the
-- type wanted is put around it.
--
-- Functions are compared deeply. What a function gives is compared the same
-- way round, and what it is given the other way round, and each parameter's
-- scheme says how it is given:
--
-- * A function given its argument evaluated, @!a -> b@, is not one given
--   it as it is, @a -> b@, either way round: the levities of the two
--   parameters are made the same. Freddy: "`map strictF xs` being refused
--   seems fine, the types don't match right?" A lambda, @\\x -> strictF x@,
--   is a lazy function that calls the strict one, and the error says so.
--
-- * A function whose parameter has a @forall@ of its own is wanted where
--   the parameter is wanted at another type, more or less general. The
--   argument is made what the function wants as an argument to a
--   constructor's polymorphic field is: what the function wants is taken
--   with type variables that stand for themselves alone, and the argument
--   is taken at types that fit those.
--
-- Anything else is the same as what it is wanted as, as "Semantic.Unify"
-- makes types the same. In particular a type that is not known yet to be a
-- function is made to be the type that is found, with nothing put around
-- the expression, so subsumption never guesses a shape.
module Semantic.Check.Subsume
  ( Coercion,
    Made,
    subsume,
    coerce,
    instantiated,
  )
where

import Semantic.Unify.Region (atMost)
import Control.Monad (when)
import Control.Monad.ST (ST)
import qualified Core.Substitute as Substitute
import qualified Core.Representation as Representation (ofLevity)
import Core.Tree.Constraints (Constraints, ConstraintsF (..))
import qualified Semantic.Check.Parameters as Parameters
import Core.Tree.Forall (Forall, ForallOver (..))
import qualified Core.Tree.Instanciation as Simple (Instanciation, InstanciationF ((::<>)), StrategyF (Mono, levity))
import qualified Core.Tree.Type as Core
import qualified Core.Tree.TypeLambda as Simple (TypeLambdaOver (..))
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Text (pack)
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Mask as Mask
import qualified Semantic.Check.Scheme as Rigid (augmentAnonymous)
import qualified Semantic.Index.Term as Term
import qualified Semantic.Index.Type2 as Type2
import Semantic.Layout (Group)
import Semantic.Scope (Environment (..), Local)
import qualified Semantic.Scope as Scope
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.CallHead as Solved (CallHead (..))
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import Semantic.Tree.Expression (Explicit (..))
import qualified Semantic.Tree.Expression as Solved (Expression (..))
import qualified Semantic.Tree.Lambda as Solved.Lambda (Lambda (..))
import qualified Semantic.Tree.Pattern as Solved.Pattern (Pattern (..))
import qualified Semantic.Unify as Unify
import qualified Semantic.Unify.Error as Unify.Error
import Syntax.Lexer (variableIdentifier)
import Syntax.Position (Position)
import Syntax.Variable (Variable (VariableIdentifier))

-- |
-- What makes a value of the type an expression is found at into one of the
-- type it is wanted at: steps done one after another.
newtype Coercion scope = Coercion [Step scope]

data Step scope
  = -- | A function made into @\\x -> result (f (argument x))@, with @x@
    -- bound as the scheme says, and given evaluated if the function is
    -- strict in it.
    Arrow
      { parameter :: !(Forall scope),
        argument :: !(Coercion scope),
        evaluate :: !Bool,
        result :: !(Coercion scope)
      }
  | -- | A value of a type with a @forall@ of its own, taken at types.
    Instantiate
      { scheme :: !(Forall scope),
        instanciation :: !(Simple.Instanciation scope)
      }
  | -- | A value made into one of a type with a @forall@ of its own: what is
    -- done inside is done whatever the variables are.
    Generalize
      { -- | The kinds of the variables, in their own scope (see
        -- 'ForallOver').
        kinds :: !(Strict.Vector (Core.Type (Local ':+ scope))),
        required :: !(Constraints scope),
        inner :: !(Coercion (Local ':+ scope))
      }

instance Shift0.Functor Coercion where
  map = Shift.mapDefault

instance Shift.Functor Coercion where
  map category (Coercion steps) = Coercion (Shift.map category <$> steps)

instance Shift0.Functor Step where
  map = Shift.mapDefault

instance Shift.Functor Step where
  map category = \case
    Arrow {parameter, argument, evaluate, result} ->
      Arrow
        { parameter = Shift.map category parameter,
          argument = Shift.map category argument,
          evaluate,
          result = Shift.map category result
        }
    Instantiate {scheme, instanciation} ->
      Instantiate
        { scheme = Shift.map category scheme,
          instanciation = Shift.map category instanciation
        }
    Generalize {kinds, required, inner} ->
      Generalize
        { kinds = Shift.map (Shift.Over category) <$> kinds,
          required = Shift.map category required,
          inner = Shift.map (Shift.Over category) inner
        }

-- |
-- What subsumption found: nothing to do, or a coercion, known once types
-- are worked out.
type Made s scope = Maybe (Unify.Solve s (Coercion scope))

-- |
-- Check that a type found for an expression may be used where another is
-- wanted, the wanted type first, as 'Unify.unify' takes them.
subsume :: Context s scope -> Position -> Unify.Type s scope -> Unify.Type s scope -> ST s (Made s scope)
subsume context position expected actual = do
  expectedScheme <- Unify.quantified expected
  actualScheme <- Unify.quantified actual
  open <- Unify.unknown expected
  case (expectedScheme, actualScheme) of
    -- A scheme that names parameters is one function of them and of the
    -- evidence, which no coercion can make of another: two such schemes
    -- have to be the same.
    (Just wanted, _) | naming wanted -> Nothing <$ Unify.unify context position expected actual
    (_, Just found) | naming found -> Nothing <$ Unify.unify context position expected actual
    -- A type with a forall of its own is wanted, as what a function gives:
    -- what is found has to be that type whatever its variables are.
    (Just wanted, _) -> generalizing context position wanted actual
    -- What is found has a forall of its own, and what is wanted is a type
    -- known to be something else: it is taken at types that fit. What is
    -- wanted at a type not worked out yet is the type found, with its
    -- forall, as a polymorphic value is given where Quick Look lets a type
    -- variable be one.
    (Nothing, Just found) | not open -> taken context position found expected
    _ -> functions context position expected actual

-- |
-- A function where another is wanted. A function that uses what it is given
-- once may be used where one that may use it more than once is wanted: the
-- multiplicity of the arrow found has to be at most that of the one wanted
-- (see "Semantic.Check.Linear").
functions :: Context s scope -> Position -> Unify.Type s scope -> Unify.Type s scope -> ST s (Made s scope)
functions context position expected actual = do
  expectedArrow <- Unify.functionParts expected
  actualArrow <- Unify.functionParts actual
  case (expectedArrow, actualArrow) of
    (Just (expectedMultiplicity, offered, expectedResult), Just (actualMultiplicity, wanted, actualResult)) -> do
      atMost context position (Unify.Error.abort position (Unify.Error.Unify context expected actual)) actualMultiplicity expectedMultiplicity
      strictness context position expected actual offered wanted
      argument <- given context position offered wanted
      result <- subsume context position expectedResult actualResult
      pure $ case (argument, result) of
        (Nothing, Nothing) -> Nothing
        _ -> Just $ do
          parameter <- binder context position offered
          evaluate <- strict context position wanted
          argument <- solved argument
          result <- solved result
          pure $ Coercion [Arrow {parameter, argument, evaluate, result}]
    _ -> Nothing <$ Unify.unify context position expected actual

-- |
-- What makes the argument a function is called with, as the type wanted of
-- the function says it is given, into what the function found wants. The
-- two are given it at the same levity.
given :: Context s scope -> Position -> Unify.Forall s scope -> Unify.Forall s scope -> ST s (Made s scope)
given context position offered wanted
  -- What a function is given whose scheme names parameters is given as it
  -- is: the two schemes have to be the same.
  | naming offered || naming wanted = Nothing <$ Unify.unify context position (asType offered) (asType wanted)
  | quantified wanted = do
      open <- opened offered
      if open
        then -- What is offered is of a type not worked out yet, and a
        -- function that wants something with a forall of its own is
        -- wanted of it: the type is that, as Quick Look would find.
          Nothing <$ Unify.unify context position (plain offered) (Core.Quantified wanted {constraints = lazily (constraints wanted)})
        else generalizing context position wanted (asType offered)
  | otherwise = case (offered, wanted) of
      (ForallOver {constraints = Value {levity = offeredLevity}}, ForallOver {constraints = Value {levity = wantedLevity}}) -> do
        Unify.mark context position Mask.Known wantedLevity
        Unify.unify context position wantedLevity offeredLevity
        taken context position offered (plain wanted)
      _ -> taken context position offered (plain wanted)
  where
    opened = \case
      scheme@ForallOver {parameters, constraints = Value {levity}}
        | null parameters -> do
            lazy <- Unify.identical levity Core.lazy
            open <- Unify.unknown (plain scheme)
            pure (lazy && open)
      _ -> pure False
    lazily = \case
      Value {} -> Value {levity = Core.lazy}
      required -> required

-- |
-- A function whose parameter is strict where one whose parameter is lazy is
-- wanted, or the other way round, is refused, with an error that says how
-- to make one into the other. A levity that is not known yet is made the
-- same by 'given'.
strictness ::
  Context s scope ->
  Position ->
  Unify.Type s scope ->
  Unify.Type s scope ->
  Unify.Forall s scope ->
  Unify.Forall s scope ->
  ST s ()
strictness context position expected actual offered wanted = case (offered, wanted) of
  (ForallOver {constraints = Value {levity = offeredLevity}}, ForallOver {constraints = Value {levity = wantedLevity}})
    | not (quantified wanted) -> do
        offeredStrict <- Unify.identical offeredLevity Core.strict
        offeredLazy <- Unify.identical offeredLevity Core.lazy
        wantedStrict <- Unify.identical wantedLevity Core.strict
        wantedLazy <- Unify.identical wantedLevity Core.lazy
        when ((offeredStrict && wantedLazy) || (offeredLazy && wantedStrict)) $
          Unify.Error.abort position (Unify.Error.Strictness context expected actual)
  _ -> pure ()

-- |
-- What makes a value of a type into one of a scheme: the scheme is taken
-- with type variables of its own, which stand for themselves alone, and
-- the value made what it is with those, which is done whatever they are.
generalizing :: Context s scope -> Position -> Unify.Forall s scope -> Unify.Type s scope -> ST s (Made s scope)
generalizing context position ForallOver {parameters, constraints, equations, result} found = do
  -- What is required of the variables is solved with them, apart from the
  -- type, which is worked out below.
  ForallOver {parameters, constraints, equations} <-
    Unify.runSolve $
      Unify.solve context position ForallOver {parameters, constraints, equations, result = Core.Constructor Type2.Bool}
  inner <- Rigid.augmentAnonymous position parameters constraints equations Mask.Runtime context
  -- What is not worked out yet is worked out outside, and is seen from
  -- inside as it is.
  let inside = Type.Substitute.Category {mapType = shift, category = Substitute.Lift Shift.Id}
  made <- subsume inner position (Type.Substitute.map inside result) (Type.Substitute.shift found)
  pure $ Just $ do
    inner <- solved made
    pure $ Coercion [Generalize {kinds = parameters, required = constraints, inner}]

-- |
-- What makes a value of a scheme into one of a type.
taken :: Context s scope -> Position -> Unify.Forall s scope -> Unify.Type s scope -> ST s (Made s scope)
taken context position offered target
  | quantified offered = do
      (typex, instanciation) <- Unify.instanciate context position offered
      rest <- subsume context position target typex
      pure $ Just $ do
        scheme <- Unify.solve context position offered
        instanciation <- Unify.solveEvidence context position instanciation
        Coercion rest <- solved rest
        pure $ Coercion (Instantiate {scheme, instanciation} : rest)
  | otherwise = subsume context position target (plain offered)

-- |
-- A value of a scheme, taken at types, as a function given something
-- after it has given a value of a type with a forall of its own is.
instantiated :: Position -> Forall scope -> Simple.Instanciation scope -> Solved.Expression Group Check scope -> Solved.Expression Group Check scope
instantiated position scheme instanciation = step position Instantiate {scheme, instanciation}

-- |
-- Whether a scheme has a @forall@ of its own, or requires something.
quantified :: Unify.Forall s scope -> Bool
quantified ForallOver {parameters, constraints} = case constraints of
  Value {} -> not (null parameters)
  Constraints {} -> True

-- |
-- Whether a scheme names parameters (see "Semantic.Check.Parameters").
naming :: Unify.Forall s scope -> Bool
naming ForallOver {constraints} = not (null (Parameters.named constraints))

-- |
-- A scheme as a type: a type with a forall of its own if it has one.
asType :: Unify.Forall s scope -> Unify.Type s scope
asType scheme
  | quantified scheme = Core.Quantified scheme
  | otherwise = plain scheme

-- |
-- The type of a scheme with no variables of its own.
plain :: Unify.Forall s scope -> Unify.Type s scope
plain ForallOver {result} =
  Type.Substitute.map
    Type.Substitute.Category
      { mapType = id,
        category = Substitute.SubstituteLocal Shift.Id (Substitute.Types Strict.Vector.empty) Scope.Singleton
      }
    result

-- |
-- The scheme a new function binds its parameter at. A levity that is not
-- known to be strict is bound lazily, as "Semantic.Check.Arrow" binds it.
binder :: Context s scope -> Position -> Unify.Forall s scope -> Unify.Solve s (Forall scope)
binder context position scheme = do
  scheme <- Unify.solve context position scheme
  pure $ case scheme of
    ForallOver {constraints = Value {levity = Core.Constructor Type2.Strict}} -> scheme
    ForallOver {constraints = Value {}} -> scheme {constraints = Value {levity = Core.lazy}}
    _ -> scheme

-- |
-- Whether a function wants its argument evaluated.
strict :: Context s scope -> Position -> Unify.Forall s scope -> Unify.Solve s Bool
strict context position = \case
  ForallOver {constraints = Value {levity}} -> do
    levity <- Unify.solve context position levity
    pure $ case levity of
      Core.Constructor Type2.Strict -> True
      _ -> False
  _ -> pure False

solved :: Made s scope -> Unify.Solve s (Coercion scope)
solved = fromMaybe (pure (Coercion []))

-- |
-- Put what subsumption found around an expression.
coerce :: Position -> Made s scope -> Solved.Expression Group Check scope -> Unify.Solve s (Solved.Expression Group Check scope)
coerce position made expression = case made of
  Nothing -> pure expression
  Just coercion -> do
    coercion <- coercion
    pure (apply position coercion expression)

apply :: Position -> Coercion scope -> Solved.Expression Group Check scope -> Solved.Expression Group Check scope
apply position (Coercion steps) expression = foldl (flip (step position)) expression steps

step :: Position -> Step scope -> Solved.Expression Group Check scope -> Solved.Expression Group Check scope
step position = \case
  Arrow {parameter, argument, evaluate, result} -> \function ->
    let levity = case parameter of
          ForallOver {constraints = Value {levity}} -> levity
          _ -> Core.lazy
        bound = apply position (shift argument) (variable position levity)
        call =
          Solved.Call
            { function = shift function,
              argument = if evaluate then Solved.Evaluated {representation = Representation.ofLevity levity, evaluated = bound} else bound
            }
     in lambda position levity parameter (apply position (shift result) call)
  Instantiate {scheme, instanciation} -> \case
    -- A name is taken at types where it is used.
    Solved.CallHead {callHead = Solved.Variable {variablePosition, variable, arguments}}
      | null arguments ->
          Solved.CallHead {callHead = Solved.Variable {variablePosition, variable, instanciation = Solved instanciation, arguments}}
    expression ->
      Solved.Call
        { function = lambda position Core.lazy scheme (Solved.CallHead {callHead = variableHead position (shift instanciation)}),
          argument = expression
        }
  Generalize {kinds, required, inner} -> \expression ->
    Solved.Generalized
      { expression =
          Known
            Simple.TypeLambdaOver
              { parameters = kinds,
                constraints = required,
                result = apply position inner (shift expression)
              }
      }

-- |
-- A function of one parameter, bound at a scheme, that is given its
-- argument at a levity. Only a function whose callers evaluate what they
-- give it, as its type says, is given it at the strict levity. The one made
-- to take something at the types it is used at is called at once with that
-- as it is, so it is lazy.
lambda ::
  Position ->
  Core.Type scope ->
  Forall scope ->
  Solved.Expression Group Check (Scope.Pattern ':+ scope) ->
  Solved.Expression Group Check scope
lambda position levity scheme body =
  Solved.Lambda
    { startPosition = position,
      levity = Solved levity,
      parameter =
        Solved.Pattern.Wildcard
          { startPosition = position,
            typex = Solved scheme,
            names = Map.singleton name position,
            forced = False
          },
      body = Solved.Lambda.Plain {plain = body}
    }
  where
    name = VariableIdentifier (variableIdentifier (pack "coerced"))

-- |
-- The parameter of the innermost 'lambda', at a levity.
variable :: Position -> Core.Type scope -> Solved.Expression Group Check (Scope.Pattern ':+ scope)
variable position levity =
  Solved.CallHead
    { callHead = variableHead position (Strict.Vector.empty Simple.::<> Simple.Mono {levity = shift levity})
    }

variableHead ::
  Position ->
  Simple.Instanciation (Scope.Pattern ':+ scope) ->
  Solved.CallHead Strict.Vector Group Check (Scope.Pattern ':+ scope)
variableHead position instanciation =
  Solved.Variable
    { variablePosition = position,
      variable = Term.Pattern Term.At,
      instanciation = Solved instanciation,
      arguments = Strict.Vector.empty
    }
