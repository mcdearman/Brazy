-- |
-- Checking an expression against the type it is wanted at. Each kind of
-- expression is checked here, and calls' heads, @case@ alternatives, @do@
-- blocks, comprehensions, lambdas and local declarations are handed to
-- their own modules. A constructor that holds something with a @forall@ of
-- its own, and what is given to @runST@, are checked against that type
-- rather than as a plain call.
module Semantic.Check.Go.Expression where

import qualified Core.Tree.Type as Levity (lazy)
import Control.Monad (when, zipWithM)
import Control.Monad.ST (ST)
import Data.Functor.Const (Const (Const))
import qualified Core.Builtin as Builtin
import qualified Core.Tree.Constructor (ConstructorF (..))
import qualified Core.Tree.Data (Data (..), DefinitionF (..))
import qualified Core.Tree.Entry (quantified)
import Core.Tree.Constraints (ConstraintsF (Value, levity))
import Core.Tree.Forall (ForallOver (..))
import Core.Tree.Instanciation (InstanciationF ((::<>)), StrategyF (Mono, levity))
import qualified Core.Tree.Data as Data
import qualified Core.Tree.Forall as Forall
import Core.Tree.Type ((#))
import qualified Core.Tree.Type as Core
import Core.Tree.TypeDeclaration (assumeData)
import qualified Core.Tree.TypeLambda as Simple
import Data.Foldable (toList)
import Data.Traversable (for)
import qualified Data.Vector.Strict as Strict.Vector
import Error (badRunSTCall, mismatchedConstructorArguments, schemeParametersBare, schemeParametersHeld, schemeParametersMissing, schemeParametersUnbound, unsupportedFeatureStrictFunctions)
import qualified Semantic.Check.Parameters as Parameters
import qualified Data.Vector.Strict as Strict (Vector)
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope
import Core.Tree.Constraints (ConstraintsF (Constraints))
import qualified Semantic.Check.Instanciate.Constructor as ConstructorInstance
import qualified Semantic.Check.Arrow as Arrow
import Semantic.Check.Context (Context (..))
import Semantic.Check.Instanciate.Data (DataInstance (DataInstance))
import qualified Semantic.Check.Instanciate.Data as DataInstance
import Semantic.Check.Instanciate.Entry (EntryInstance (..))
import qualified Semantic.Check.Instanciate.Entry as EntryInstance (holding, levity, multiplicity)
import qualified Semantic.Check.Go.Alternative as Alternative
import qualified Semantic.Check.Go.CallHead as CallHead
import qualified Semantic.Check.Go.Comprehension as Comprehension
import qualified Semantic.Check.Go.Declarations as Declarations
import qualified Semantic.Check.Go.Definition4 as Definition4
import qualified Semantic.Check.Go.Do as Do
import qualified Semantic.Check.Go.Lambda as Lambda
import qualified Semantic.Check.Linear as Linear
import qualified Data.Strict.Vector1 as Strict.Vector1
import qualified Semantic.Check.Go.Body as Body
import qualified Semantic.Check.Mask as Mask
import qualified Semantic.Check.Simple.Data as Simple.Data
import qualified Semantic.Check.QuickLook as QuickLook
import qualified Semantic.Check.Anonymous as Anonymous
import Semantic.Unify.Type (instanced)
import qualified Semantic.Check.Subsume as Subsume
import Semantic.Check.Scheme (instanciate)
import qualified Semantic.Check.Scheme as Rigid (augmentAnonymous)
import qualified Semantic.Check.Temporary.ConstructorInfo as ConstructorInfo
import qualified Semantic.Check.Temporary.Pattern as Pattern
import qualified Semantic.Check.Temporary.UpdateInfo as UpdateInfo
import qualified Semantic.Check.Binding.Term as TermBinding (TermBinding (..), Type (..))
import qualified Semantic.Check.TypeAnnotation as Annotation
import qualified Semantic.Check.Binding.Type as TypeBinding
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Local as Local (Index (Local))
import qualified Semantic.Index.Table.Term as Term ((!))
import qualified Semantic.Index.Table.Type as Type ((!))
import qualified Semantic.Index.Term as Term.Index (Bound (At), Index (..))
import qualified Data.Map as Map
import qualified Data.Text as Text
import qualified Semantic.Tree.Lambda as Semantic.Lambda (Lambda (..))
import qualified Semantic.Tree.Pattern as Semantic.Pattern (Pattern (..))
import Syntax.Lexer (variableIdentifier)
import Syntax.Variable (Variable (VariableIdentifier))
import qualified Semantic.Index.Type2 as Type2
import Semantic.Layout (Group)
import Semantic.Stage (Check, Resolve)
import qualified Core.Representation as Representation (Representation (Boxed))
import qualified Semantic.Check.Representation as Representation (known)
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import qualified Semantic.Tree.CallHead as Head (CallHead (..))
import Semantic.Tree.Combinators.Inferred (Inferred (Inferred, Solved))
import Semantic.Tree.Expression (Explicit (..))
import qualified Semantic.Tree.Expression as Semantic (Expression (..), Field (..))
import qualified Semantic.Tree.Expression as Solved
import qualified Semantic.Unify as Unify
import Syntax.Position (Position, internal)
import Prelude hiding (Bool (False, True))
import qualified Prelude
import qualified Core.Substitute as Substitute
import qualified Core.Type.Substitute as Type.Substitute

-- |
-- What an expression is, once what is worked out of it while it is checked
-- is known.
type Solve s scope = Unify.Solve s (Solved.Expression Group Check scope)

-- |
-- Check an expression that is to be something a constructor holds, which
-- the constructor uses as often as its field's multiplicity says.
inField :: Context s scope -> EntryInstance s scope -> Semantic.Expression Group Resolve scope -> ST s (Solve s scope)
inField context instancex = fill (Linear.scaled (EntryInstance.multiplicity instancex) context) instancex

-- |
-- Check an expression that is to be something a constructor holds.
fill :: Context s scope -> EntryInstance s scope -> Semantic.Expression Group Resolve scope -> ST s (Solve s scope)
fill context EntryInstance {quantified = Prelude.False, entry} expression = check context entry expression
fill context EntryInstance {position, scheme} expression = generalize context position scheme expression

-- |
-- Check an expression against a type with a @forall@ of its own. The
-- expression has to have the type whatever the variables of the @forall@
-- are, so they are type variables nothing is known of while it is checked,
-- but for what the type says is required of them.
generalize ::
  Context s scope ->
  Position ->
  Unify.Forall s scope ->
  Semantic.Expression Group Resolve scope ->
  ST s (Solve s scope)
generalize context position ForallOver {parameters, constraints, equations, result} expression = do
  -- What is required of the variables is known from what is written: it
  -- is solved with them, apart from the type, which is worked out below.
  ForallOver {parameters, constraints, equations} <-
    Unify.runSolve $
      Unify.solve context position ForallOver {parameters, constraints, equations, result = Core.Constructor Type2.Bool}
  inner <- Rigid.augmentAnonymous position parameters constraints equations Mask.Runtime context
  -- What is not worked out yet is worked out outside, and is seen from
  -- inside as it is.
  let inside = Type.Substitute.Category {mapType = shift, category = Substitute.Lift Shift.Id}
      resultType = Type.Substitute.map inside result
  -- What requires something and names parameters is one function of the
  -- evidence and the parameters, so it is a lambda of the parameters. A
  -- name of something that takes them is made one.
  expression <- case constraints of
    Constraints {} ->
      Parameters.wanted resultType >>= \case
        Just (count, _) -> case expression of
          Semantic.Lambda {} -> pure expression
          Semantic.CallHead {callHead}
            | null (Head.arguments callHead) -> pure (etaExpanded count position expression)
          _ -> schemeParametersHeld position
        Nothing -> pure expression
    _ -> pure expression
  body <- check inner resultType (shift expression)
  pure $ do
    result <- body
    pure Solved.Generalized {expression = Known Simple.TypeLambdaOver {parameters, constraints, result}}

-- |
-- A constructor and what it is given, if an expression is that.
construction ::
  Semantic.Expression Group Resolve scope ->
  [Semantic.Expression Group Resolve scope] ->
  Maybe (Position, Constructor.Index scope, [Semantic.Expression Group Resolve scope])
construction expression arguments = case expression of
  Semantic.Call {function, argument} -> construction function (argument : arguments)
  Semantic.CallHead {callHead = Head.Constructor {constructorPosition, constructor, arguments = given}} ->
    Just (constructorPosition, constructor, toList given ++ arguments)
  _ -> Nothing

-- |
-- Check a constructor together with what it is given, if it holds
-- something of a type with a @forall@. Such a constructor is not a function
-- that can be given anything: what it is given there is checked against
-- that type.
--
-- The last thing it is given may be given through a function, if the
-- function can do nothing but apply: if its type is
-- @(a -> b) -> a -> b@ for any @a@ and @b@. The function is still called,
-- since it may differ from another of that type in what it evaluates.
holding ::
  Context s scope ->
  Unify.Type s scope ->
  Position ->
  Constructor.Index scope ->
  [Semantic.Expression Group Resolve scope] ->
  Maybe (Position, Term.Index.Index scope) ->
  ST s (Maybe (Solve s scope))
holding
  context@Context {typeEnvironment, termEnvironment}
  resultType
  constructorPosition
  constructor@Constructor.Index {typeIndex, constructorIndex}
  arguments
  through = do
    datax <- do
      let get index = assumeData <$> TypeBinding.content (typeEnvironment Type.! index)
      Builtin.index pure get typeIndex
    let Core.Tree.Data.Data {definition = Core.Tree.Data.Definition {constructors = declared}} = datax
        Core.Tree.Constructor.Constructor {entries = held} = declared Strict.Vector.! constructorIndex
    applies <- case through of
      Nothing -> pure Prelude.True
      Just (_, variable) -> do
        let TermBinding.TermBinding {typex = binding} = termEnvironment Term.! variable
        applying <$> binding
    if any Core.Tree.Entry.quantified held && applies
      then do
        DataInstance {constructors} <-
          Simple.Data.instanciate ConstructorInstance.Build context constructorPosition datax
        let instancex = constructors Strict.Vector.! constructorIndex
            entries = toList (ConstructorInstance.entries instancex)
            base = DataInstance.constructed instancex typeIndex
            (filled, rest) = splitAt (length arguments) entries
        when (length arguments > length entries) $ mismatchedConstructorArguments constructorPosition
        ConstructorInstance.mark context instancex
        made <- Linear.weakened context (foldr EntryInstance.holding base rest)
        Unify.unify context constructorPosition resultType made
        arguments <- zipWithM (inField context) filled arguments
        constructorInfo <- ConstructorInstance.built context instancex
        let made given = do
              callHead <- CallHead.constructor context constructorPosition constructor constructorInfo
              given <- sequence given
              pure Solved.CallHead {callHead = callHead (Strict.Vector.fromList given)}
        pure $ Just $ case (through, reverse arguments) of
          (Just (variablePosition, variable), final : before) -> do
            callHead <- CallHead.variable context variablePosition variable (Strict.Vector.empty ::<> Mono {levity = Levity.lazy})
            made <- made (reverse before)
            final <- final
            pure Solved.CallHead {callHead = callHead (Strict.Vector.fromList [made, final])}
          _ -> made arguments
      else pure Nothing

-- |
-- Where an expression is, as near as it says: where it starts, or where
-- what it calls is.
expressionPosition :: Semantic.Expression layout stage scope -> Position
expressionPosition = \case
  Semantic.CallHead {callHead} -> headPosition callHead
  Semantic.Call {function} -> expressionPosition function
  Semantic.Record {constructorPosition} -> constructorPosition
  Semantic.Update {updatePosition} -> updatePosition
  Semantic.RightSection {operatorPosition} -> operatorPosition
  Semantic.LeftSection {operatorPosition} -> operatorPosition
  Semantic.Annotation {operatorPosition} -> operatorPosition
  Semantic.If {condition} -> expressionPosition condition
  Semantic.Evaluated {evaluated} -> expressionPosition evaluated
  Semantic.EvaluatedAt {evaluated} -> expressionPosition evaluated
  Semantic.Let {} -> internal
  Semantic.MultiwayIf {} -> internal
  Semantic.Generalized {} -> internal
  Semantic.Saturated {saturated} -> expressionPosition saturated
  Semantic.Uncurried {uncurried} -> expressionPosition uncurried
  expression -> Semantic.startPosition expression

headPosition :: Head.CallHead arguments layout stage scope -> Position
headPosition = \case
  Head.Variable {variablePosition} -> variablePosition
  Head.Constructor {constructorPosition} -> constructorPosition
  Head.Selector {selectorPosition} -> selectorPosition
  Head.Method {methodPosition} -> methodPosition

-- |
-- Check what a function is given, one argument at a time, against the type
-- of the function as far as it is known, as the scheme of its parameter
-- says: an argument with a @forall@ of its own is checked against it as
-- what a constructor holds is, and an argument at a strict levity, as a
-- function of type @!a -> b@ is given, is marked to be evaluated first.
-- The levity has to be known where the function is called. What is left of
-- the type once it has them all is given back.
--
-- A function whose type is found to have a @forall@ of its own once it has
-- some of its arguments, as @f :: Int -> forall a. a -> a@ has after one,
-- is taken at types there, and given the rest after that. The arguments
-- given before are given back, and what is done with the call of the
-- function with them to give it the rest.
given ::
  Context s scope ->
  Unify.Type s scope ->
  [Semantic.Expression Group Resolve scope] ->
  ST s (Unify.Type s scope, [Solve s scope], Unify.Solve s (Solved.Expression Group Check scope -> Solved.Expression Group Check scope))
given context function = \case
  [] -> pure (function, [], pure id)
  arguments@(argument : _) ->
    Unify.quantified function >>= \case
      Just scheme -> do
        let position = expressionPosition argument
        (instanced, instanciation) <- Unify.instanciate context position scheme
        (remaining, applied, after) <- given context instanced arguments
        pure
          ( remaining,
            [],
            do
              scheme <- Unify.solve context position scheme
              instanciation <- Unify.solveEvidence context position instanciation
              applied <- sequence applied
              after <- after
              pure $ \called ->
                after (foldl (\function argument -> Solved.Call {function, argument}) (Subsume.instantiated position scheme instanciation called) applied)
          )
      Nothing -> plainly arguments
  where
    plainly = \case
      [] -> error "an argument"
      argument : rest -> do
        let position = expressionPosition argument
        (parameter, multiplicity, result) <- Arrow.parameter context position function
        Unify.mark context position Mask.Known (EntryInstance.levity parameter)
        -- What is given evaluated is only given where it is known how it is
        -- kept.
        kept <- case parameter of
          EntryInstance {quantified = Prelude.False, entry} -> Representation.known context position entry
          _ -> pure (pure Representation.Boxed)
        -- What the argument uses is used as often as the function uses it.
        argument <- fill (Linear.scaled multiplicity context) parameter argument
        let marked = do
              argument <- argument
              levity <- Unify.solve context position (EntryInstance.levity parameter)
              case levity of
                Core.Constructor Type2.Strict -> do
                  representation <- kept
                  pure Solved.Evaluated {representation, evaluated = argument}
                Core.Constructor Type2.Lazy -> pure argument
                -- A levity that is a variable is one of a class's, in its
                -- default, which is put in each instance with the levity known
                -- (see 'Solved.EvaluatedAt'). What has a @forall@ of its own is
                -- held as a function of its evidence, which is no help here.
                _
                  | quantified parameter -> unsupportedFeatureStrictFunctions position
                  | otherwise -> do
                      scheme <- Unify.solve context position (scheme parameter)
                      pure Solved.EvaluatedAt {scheme, evaluated = argument}
        (remaining, rest, after) <- given context result rest
        pure (remaining, marked : rest, after)

-- |
-- The type a number is made at. One written unboxed, as @1#@, has its
-- unboxed type and is made as the boxed type whose value it is: an @Int#@
-- is an @Int@ that is evaluated. Any other is made at its own type.
literalAt ::
  Context s scope ->
  Position ->
  Prelude.Bool ->
  Type2.Index scope ->
  Type2.Index scope ->
  Unify.Type s scope ->
  ST s (Unify.Type s scope)
literalAt context position unboxed unboxedType boxedType typex
  | unboxed = do
      Unify.unify context position typex (Core.constructor unboxedType)
      pure (Core.constructor boxedType)
  | otherwise = pure typex

-- |
-- Whether a function can do nothing but apply: whether its type is
-- @(a -> b) -> a -> b@ for any @a@ and @b@.
applying :: TermBinding.Type s scope -> Prelude.Bool
applying = \case
  TermBinding.Rigid
    ForallOver
      { parameters,
        constraints = Value {},
        result =
          Core.Function
            _
            (Core.Function _ (Core.Variable from) (Core.Variable to))
            (Core.Function _ (Core.Variable from') (Core.Variable to'))
      } -> length parameters >= 2 && from == from' && to == to' && from /= to
  _ -> Prelude.False

-- |
-- Check an expression against the type it is wanted at. A type with a
-- @forall@ of its own, as a signature may give one after an arrow or Quick
-- Look may find for a type variable, is checked as what a constructor holds
-- with that type is: whatever its variables are.
--
-- A function type that gives a type with a @forall@ of its own after some
-- arguments, as @Int -> forall a. a -> a@, is skolemised deeply, as practical
-- type inference for arbitrary-rank types does: a call or a variable checked
-- against it is checked as the function @\x -> e x@, so that the @forall@
-- is met, and its variables made, before what is called is taken at types.
check :: Context s scope -> Unify.Type s scope -> Semantic.Expression Group Resolve scope -> ST s (Solve s scope)
check context typex expression =
  Unify.quantified typex >>= \case
    Just scheme -> generalize context (expressionPosition expression) scheme expression
    Nothing -> do
      count <- nested 0 typex
      if count > 0 && applied expression
        then rho context typex (expanded count (expressionPosition expression) expression)
        else rho context typex expression
  where
    -- How many arguments a function type takes before it gives a type with
    -- a forall of its own, if it does.
    nested :: Int -> Unify.Type s scope -> ST s Int
    nested count typex =
      Unify.quantified typex >>= \case
        Just _ | count > 0 -> pure count
        _ ->
          Unify.function typex >>= \case
            Just (_, result) -> nested (count + 1) result
            Nothing -> pure 0
    applied = \case
      Semantic.CallHead {} -> Prelude.True
      Semantic.Call {} -> Prelude.True
      _ -> Prelude.False

-- |
-- An expression made a function of some arguments that it is given:
-- @\x -> e x@.
expanded :: Int -> Position -> Semantic.Expression Group Resolve scope -> Semantic.Expression Group Resolve scope
expanded count position expression
  | count <= 0 = expression
  | otherwise =
      Semantic.Lambda
        { startPosition = position,
          levity = Inferred,
          parameter =
            Semantic.Pattern.Wildcard
              { startPosition = position,
                typex = Inferred,
                names = Map.singleton (VariableIdentifier (variableIdentifier (Text.pack "expanded"))) position,
                forced = Prelude.False
              },
          body =
            Semantic.Lambda.Plain
              { plain =
                  expanded
                    (count - 1)
                    position
                    Semantic.Call
                      { function = shift expression,
                        argument =
                          Semantic.CallHead
                            { callHead =
                                Head.Variable
                                  { variablePosition = position,
                                    variable = Term.Index.Pattern Term.Index.At,
                                    instanciation = Inferred,
                                    arguments = Strict.Vector.empty
                                  }
                            }
                      }
              }
        }

-- |
-- A lambda checked against a function type.
plainLambda ::
  Context s scope ->
  Unify.Type s scope ->
  Position ->
  Semantic.Pattern.Pattern Position Resolve scope ->
  Semantic.Lambda.Lambda Group Resolve (Scope.Pattern ':+ scope) ->
  ST s (Solve s scope)
plainLambda context typex startPosition parameter body = do
  -- What the function is to be is said before its parameter is looked at:
  -- matching on a constructor that says what type it makes tells nothing
  -- of a type that is not known yet.
  (parameter, levity, resultType) <- Arrow.bound context startPosition typex parameter
  body <- Lambda.check (Pattern.augment parameter context) (Type.Substitute.shift resultType) body
  Linear.close context parameter
  Pattern.sealed context parameter [typex]
  pure $ do
    parameter <- Pattern.solve context parameter
    levity <- Unify.solve context startPosition levity
    body <- body
    pure Solved.Lambda {startPosition, levity = Solved levity, parameter, body}

-- |
-- Something whose scheme names parameters, given them all at once, as the
-- arguments it is written with first, and then given anything after them
-- as any function is. The parameters are checked as the arguments of the
-- function they are inside, each against its own scheme.
parameterised ::
  Context s scope ->
  Unify.Type s scope ->
  Position ->
  CallHead.Given Strict.Vector Group s scope ->
  Int ->
  Unify.Type s scope ->
  [Semantic.Expression Group Resolve scope] ->
  ST s (Solve s scope)
parameterised context typex position checked count inner arguments = do
  let (parameters, later) = splitAt count arguments
  QuickLook.quickLook context position inner arguments typex
  (rest, parameters, _) <- given context inner parameters
  (remaining, later, after) <- given context rest later
  made <- Subsume.subsume context position typex remaining
  pure $ do
    callHead <- checked
    parameters <- sequence parameters
    later <- sequence later
    after <- after
    let saturated =
          Solved.Saturated
            { saturated = Solved.CallHead {callHead = callHead Strict.Vector.empty},
              saturatedArguments = Strict.Vector.fromList parameters
            }
    Subsume.coerce position made $ after (foldl (\function argument -> Solved.Call {function, argument}) saturated later)

-- |
-- Whether what is called takes evidence where it takes a scheme's
-- parameters, in the same call: a variable whose scheme requires something
-- and names parameters, or a method, which may require something of its
-- own.
evidenced :: Context s scope -> Head.CallHead arguments layout Resolve scope -> ST s Prelude.Bool
evidenced Context {termEnvironment} = \case
  Head.Variable {variable} -> do
    let TermBinding.TermBinding {typex = binding} = termEnvironment Term.! variable
    binding >>= \case
      TermBinding.Rigid ForallOver {constraints = Constraints {}, result} -> parameterised' result
      TermBinding.Wobbly ForallOver {constraints = Constraints {}, result} -> parameterised' result
      _ -> pure Prelude.False
  Head.Method {} -> pure Prelude.True
  _ -> pure Prelude.False
  where
    parameterised' :: Core.TypeF logical scope' -> ST s Prelude.Bool
    parameterised' = \case
      Core.Call (Core.Constructor (Type2.Parameters _)) _ -> pure Prelude.True
      _ -> pure Prelude.False

-- |
-- Something that takes a scheme's parameters made a lambda of them that
-- gives it them: @\\x y -> f x y@.
etaExpanded :: Int -> Position -> Semantic.Expression Group Resolve scope -> Semantic.Expression Group Resolve scope
etaExpanded count position call =
  Semantic.Lambda
    { startPosition = position,
      levity = Inferred,
      parameter = wildcard,
      body = go (count - 1) (shift call) [variable]
    }
  where
    go :: Int -> Semantic.Expression Group Resolve scope' -> [Semantic.Expression Group Resolve scope'] -> Semantic.Lambda.Lambda Group Resolve scope'
    go left called given
      | left <= 0 = Semantic.Lambda.Plain {plain = applied called (reverse given)}
      | otherwise =
          Semantic.Lambda.Bound
            { boundPosition = position,
              levity = Inferred,
              parameter = wildcard,
              body = go (left - 1) (shift called) (variable : map shift given)
            }
    applied called given = case called of
      Semantic.CallHead {callHead} -> Semantic.CallHead {callHead = callHead {Head.arguments = Strict.Vector.fromList given}}
      _ -> error "a lambda that gives a scheme's parameters to what is not a name"
    wildcard :: Semantic.Pattern.Pattern Position Resolve scope'
    wildcard =
      Semantic.Pattern.Wildcard
        { startPosition = position,
          typex = Inferred,
          names = Map.singleton (VariableIdentifier (variableIdentifier (Text.pack "parameter"))) position,
          forced = Prelude.False
        }
    variable :: Semantic.Expression Group Resolve (Scope.Pattern ':+ scope')
    variable =
      Semantic.CallHead
        { callHead =
            Head.Variable
              { variablePosition = position,
                variable = Term.Index.Pattern Term.Index.At,
                instanciation = Inferred,
                arguments = Strict.Vector.empty
              }
        }

rho :: Context s scope -> Unify.Type s scope -> Semantic.Expression Group Resolve scope -> ST s (Solve s scope)
rho context@Context {termEnvironment} typex call@Semantic.CallHead {callHead} = do
  let arguments = Head.arguments callHead
  special <- case (callHead, toList arguments) of
    -- An action given to runST through a function that only applies, as in
    -- @runST $ do ...@. Running the action is all that is left of it: what
    -- such a function could evaluate first is the action, and running it
    -- evaluates that.
    (Head.Variable {variable}, [Semantic.RunSTAlone {startPosition}, imperative]) -> do
      let TermBinding.TermBinding {typex = binding} = termEnvironment Term.! variable
      applies <- applying <$> binding
      if applies
        then Just <$> check context typex Semantic.RunST {startPosition, imperative}
        else badRunSTCall startPosition
    -- A constructor given the last thing it is given through a function
    -- that only applies, as in @C $ x@.
    (Head.Variable {variablePosition, variable}, [left, right])
      | Just (position, constructor, given) <- construction left [] ->
          holding context typex position constructor (given ++ [right]) (Just (variablePosition, variable))
    _
      | Just (position, constructor, given) <- construction call [] ->
          holding context typex position constructor given Nothing
      | otherwise -> pure Nothing
  case special of
    Just expression -> pure expression
    Nothing -> do
      let position = headPosition callHead
      expected <- Parameters.wanted typex
      -- Something that takes a scheme's parameters with evidence, given
      -- where such a scheme is wanted, is made a lambda of the parameters
      -- that gives it them: it is one function of both, and what is wanted
      -- is a function of the parameters alone.
      expand <- case expected of
        Just (count, _) | null arguments -> do
          separate <- evidenced context callHead
          pure (if separate then Just count else Nothing)
        _ -> pure Nothing
      case expand of
        Just count -> check context typex (etaExpanded count position call)
        Nothing -> do
          -- What is called is looked at first, so that a function that is
          -- given its argument evaluated is known to be one before what it is
          -- given is checked.
          function <- Arrow.freshResult
          checked <- CallHead.check context function callHead
          Parameters.wanted function >>= \case
            Just (count, inner)
              | length arguments >= count -> parameterised context typex position checked count inner (toList arguments)
              | not (null arguments) -> schemeParametersMissing position (length arguments) count
              | Nothing <- expected -> schemeParametersBare position count
            _ -> do
              QuickLook.quickLook context position function (toList arguments) typex
              (remaining, arguments, after) <- given context function (toList arguments)
              made <- Subsume.subsume context position typex remaining
              pure $ do
                callHead <- checked
                arguments <- sequence arguments
                after <- after
                Subsume.coerce position made $ after Solved.CallHead {callHead = callHead (Strict.Vector.fromList arguments)}
rho
  context@Context {typeEnvironment}
  typex
  Semantic.Record
    { constructorPosition,
      constructor,
      fields
    } =
    do
      let Constructor.Index {typeIndex, constructorIndex} = constructor
      datax <- do
        let get index = assumeData <$> TypeBinding.content (typeEnvironment Type.! index)
        Builtin.index pure get typeIndex
      DataInstance {constructors} <-
        Simple.Data.instanciate ConstructorInstance.Build context constructorPosition datax
      let instancex = constructors Strict.Vector.! constructorIndex
          base = DataInstance.constructed instancex typeIndex
          entries = ConstructorInstance.entries instancex
          lookup index = inField context (entries Strict.Vector.! index)
      ConstructorInstance.mark context instancex
      Unify.unify context constructorPosition typex base
      constructorInfo <- ConstructorInstance.built context instancex
      let checkField Semantic.Field {index, field} = do
            field <- lookup index field
            pure $ do
              field <- field
              pure Solved.Field {index, field}
      fields <- traverse checkField fields
      pure $ do
        fields <- sequence fields
        constructorInfo <- ConstructorInfo.solve context constructorInfo
        pure
          Solved.Record
            { constructorPosition,
              constructor,
              constructorInfo = Solved constructorInfo,
              fields
            }
rho context typex Semantic.List {startPosition, items} = do
  inner <- Unify.fresh Core.typex
  Unify.unify context startPosition typex (Core.list inner)
  items <- traverse (check context inner) items
  pure $ do
    items <- sequence items
    pure Solved.List {startPosition, items}
rho context resultType call@Semantic.Call {function, argument} = do
  special <- case call of
    _
      | Just (position, constructor, arguments) <- construction call [] ->
          holding context resultType position constructor arguments Nothing
      | otherwise -> pure Nothing
  case special of
    Just expression -> pure expression
    Nothing -> do
      functionType <- Arrow.freshResult
      function <- check context functionType function
      (remaining, arguments, after) <- given context functionType [argument]
      made <- Subsume.subsume context (expressionPosition call) resultType remaining
      pure $ do
        function <- function
        arguments <- sequence arguments
        after <- after
        Subsume.coerce (expressionPosition call) made $ after $ case arguments of
          [argument] -> Solved.Call {function, argument}
          [] -> function
          _ -> error "one argument"
rho context typex Semantic.Let {declarations, letBody} = do
  Declarations.Checked {inner, checked = declarations, closing} <- Declarations.check context declarations
  letBody <- check inner (Type.Substitute.shift typex) letBody
  closing
  pure $ do
    declarations <- declarations
    letBody <- letBody
    pure Solved.Let {declarations, letBody}
rho context typex Semantic.If {condition, thenx, elsex} = do
  condition <- check context Core.bool condition
  branched <- Linear.branches context [check context typex thenx, check context typex elsex]
  let (thenx, elsex) = case branched of
        [thenx, elsex] -> (thenx, elsex)
        _ -> error "two branches"
  pure $ do
    condition <- condition
    thenx <- thenx
    elsex <- elsex
    pure Solved.If {condition, thenx, elsex}
rho context typex Semantic.MultiwayIf {branches} = do
  branches <- Linear.branches context (Body.check context typex <$> toList branches)
  branches <- pure (Strict.Vector1.fromList' (head branches) (drop 1 branches))
  pure $ do
    branches <- sequence branches
    pure Solved.MultiwayIf {branches}
rho context typex Semantic.Integer {startPosition, integer, unboxed} = do
  numeric <- literalAt context startPosition unboxed Type2.UnboxedInt Type2.Int typex
  evidence <- Unify.constrain context startPosition Type2.Num numeric
  pure $ do
    evidence <- Unify.solveEvidence context startPosition evidence
    pure Solved.Integer {startPosition, integer, unboxed, evidence = Solved evidence}
rho context typex Semantic.Float {startPosition, float, unboxed} = do
  numeric <- literalAt context startPosition unboxed Type2.UnboxedDouble Type2.Double typex
  evidence <- Unify.constrain context startPosition Type2.Fractional numeric
  pure $ do
    evidence <- Unify.solveEvidence context startPosition evidence
    pure Solved.Float {startPosition, float, unboxed, evidence = Solved evidence}
rho context typex Semantic.String {startPosition, string} = do
  Unify.unify context startPosition typex (Core.list Core.char)
  pure $ pure Solved.String {startPosition, string}
rho context typex Semantic.Character {startPosition, character} = do
  Unify.unify context startPosition typex Core.char
  pure $ pure Solved.Character {startPosition, character}
rho context typex Semantic.Tuple {startPosition, elements} = do
  -- The tuple's type is made what is wanted first, so that an element
  -- wanted at a type with a forall of its own is checked against it.
  types <- for elements $ \_ -> Unify.fresh Core.typex
  let target = foldl (#) (Core.tupling $ length elements) types
  Unify.unify context startPosition typex target
  elements <- sequence (Strict.Vector.zipWith (check context) types elements)
  pure $ do
    elements <- sequence elements
    pure Solved.Tuple {startPosition, elements}
rho context typex Semantic.Comprehension {startPosition, statements} = do
  -- What a comprehension holds is used once for each item.
  statements <- Comprehension.check (Linear.scaledMany context) typex statements
  pure $ do
    statements <- statements
    pure Solved.Comprehension {startPosition, statements}
rho
  context@Context {typeEnvironment}
  typex
  Semantic.Update
    { base,
      updatePosition,
      updateType,
      updates,
      permissive
    } = do
    datax <- do
      let get index = assumeData <$> TypeBinding.content (typeEnvironment Type.! index)
      Builtin.index pure get updateType
    instancex <- Simple.Data.instanciateMark context updatePosition datax
    let typex' = DataInstance.baseType instancex updateType
        updateInfo = DataInstance.updateInfo instancex
        checkSelect Semantic.Field {index, field} = do
          -- What is put in has the type that the value holds there, in
          -- every constructor that holds it.
          Simple.Data.agree context updatePosition datax instancex index
          Unify.unify context updatePosition typex (DataInstance.selected instancex updateType index)
          field <- inField context (DataInstance.selectorEntry instancex index) field
          pure $ do
            field <- field
            pure Solved.Field {index, field}
    Unify.unify context updatePosition typex typex'
    -- What is not put in again is left, so the value is used where it may
    -- be used more than once.
    base <- check (Linear.scaledMany context) typex base
    representation <- Representation.known context updatePosition typex
    updates <- sequence $ flip fmap updates checkSelect
    pure $ do
      base <- base
      -- A struct is evaluated before it is updated.
      representation <- representation
      let given = case representation of
            Representation.Boxed -> base
            _ -> Solved.Evaluated {representation, evaluated = base}
      updates <- sequence updates
      updateInfo <- UpdateInfo.solve context updateInfo
      pure
        Solved.Update
          { base = given,
            updatePosition,
            updateType,
            updates,
            updateInfo = Solved updateInfo,
            permissive
          }
rho context typex Semantic.Case {startPosition, scrutinee, cases} = do
  binder <- Arrow.freshResult
  let position = expressionPosition scrutinee
  -- What is taken apart is used as often as what its patterns name is,
  -- which is worked out from their uses.
  multiplicity <- Linear.arrowMultiplicity context
  scrutinee <- check (Linear.scaled multiplicity context) binder scrutinee
  representation <- Representation.known context position binder
  cases <- Linear.branches context (Alternative.check context multiplicity typex binder <$> toList cases)
  cases <- pure (Strict.Vector.fromList cases)
  pure $ do
    scrutinee <- scrutinee
    cases <- sequence cases
    -- What is not boxed is always evaluated, so it is evaluated before it is
    -- matched against anything.
    representation <- representation
    let given = case representation of
          Representation.Boxed -> scrutinee
          _ -> Solved.Evaluated {representation, evaluated = scrutinee}
    pure Solved.Case {startPosition, scrutinee = given, cases}
rho context typex Semantic.Do {startPosition, dox} = do
  dox <- Do.check context typex dox
  pure $ do
    dox <- dox
    pure Solved.Do {startPosition, dox}
rho context typex lambda@Semantic.Lambda {startPosition, parameter, body} =
  Parameters.wanted typex >>= \case
    -- A lambda where a scheme's parameters are wanted takes so many of its
    -- parameters all at once, and is otherwise checked as the function they
    -- are inside.
    Just (count, inner) -> do
      let bound = 1 + lambdaParameters body
      when (bound < count) $ schemeParametersUnbound startPosition bound count
      checked <- rho context inner lambda
      pure $ do
        uncurried <- checked
        pure Solved.Uncurried {uncurriedCount = count, uncurried}
    Nothing -> plainLambda context typex startPosition parameter body
  where
    lambdaParameters :: Semantic.Lambda.Lambda layout stage scope' -> Int
    lambdaParameters = \case
      Semantic.Lambda.Plain {} -> 0
      Semantic.Lambda.Bound {body = inner} -> 1 + lambdaParameters inner
rho context typex Semantic.LambdaCase {startPosition, cases} = do
  -- What the function is to be is said first, as for a lambda, so that a
  -- @\case@ can be a strict function, @!a -> b@. What it matches is then
  -- taken as what may not have been evaluated, as a lambda's parameter is
  -- where its levity is not known.
  (EntryInstance {quantified, entry, levity = parameterLevity}, multiplicity, resultType) <- Arrow.parameter context startPosition typex
  parameterType <-
    if quantified
      then do
        parameterType <- Unify.fresh Core.typex
        Unify.unify context startPosition typex (Core.Function multiplicity parameterType resultType)
        pure parameterType
      else pure entry
  cases <- Linear.branches context (Alternative.check context multiplicity resultType parameterType <$> toList cases)
  cases <- pure (Strict.Vector.fromList cases)
  pure $ do
    cases <- sequence cases
    given <- if quantified then pure Core.lazy else Unify.solve context startPosition parameterLevity
    pure Solved.LambdaCase {startPosition, levity = Solved given, cases}
rho context typex Semantic.RightSection {left, operatorPosition, right} = do
  argumentType1 <- Unify.fresh Core.typex
  argumentType2 <- Unify.fresh Core.typex
  result <- Arrow.freshResult
  multiplicity1 <- Linear.arrowMultiplicity context
  multiplicity2 <- Linear.arrowMultiplicity context
  let target = Core.Function multiplicity1 argumentType1 (Core.Function multiplicity2 argumentType2 result)
  left <- CallHead.check context target left
  right <- check (Linear.scaled multiplicity2 context) argumentType2 right
  Unify.unify context operatorPosition typex (Core.Function multiplicity1 argumentType1 result)
  pure $ do
    left <- left
    right <- right
    pure Solved.RightSection {operatorPosition, left = left (Const ()), right}
rho context typex Semantic.LeftSection {operator, operatorPosition, operand} = do
  argumentType1 <- Unify.fresh Core.typex
  argumentType2 <- Unify.fresh Core.typex
  result <- Arrow.freshResult
  multiplicity1 <- Linear.arrowMultiplicity context
  multiplicity2 <- Linear.arrowMultiplicity context
  let target = Core.Function multiplicity1 argumentType1 (Core.Function multiplicity2 argumentType2 result)
  operator <- CallHead.check context target operator
  operand <- check (Linear.scaled multiplicity1 context) argumentType1 operand
  Unify.unify context operatorPosition typex (Core.Function multiplicity2 argumentType2 result)
  pure $ do
    operator <- operator
    operand <- operand
    pure Solved.LeftSection {operatorPosition, operator = operator (Const ()), operand}
rho context typex Semantic.Annotation {expression = Explicit expression, operatorPosition, annotation} = do
  annotation <- Annotation.checkAnnotation context annotation
  let annotation' = Forall.simplify annotation
  -- One with no variables that requires nothing is only the expression.
  -- Any other is given a name, to be used at some types.
  let bound = case annotation' of
        ForallOver {parameters, constraints = Value {}} -> not (null parameters)
        _ -> Prelude.True
  expression <- Definition4.checkAnnotation bound context annotation $
    \context typex -> check context typex expression
  (typex', instanciation) <- instanciate context operatorPosition annotation'
  made <- Subsume.subsume context operatorPosition typex typex'
  pure $ do
    expression <- expression
    instanciation <- Unify.solveEvidence context operatorPosition instanciation
    Subsume.coerce operatorPosition made $
      Solved.Annotation
        { operatorPosition,
          expression = Known expression,
          annotation,
          instanciation = Solved instanciation
        }
-- What is run has to be an action whatever its state is, so that nothing of
-- the state can be part of what it gives: its type is one with a forall,
--
-- > forall s. ST s a
--
-- for the type @a@ that is wanted.
-- What an anonymous newtype holds is checked against what it is around:
-- whatever its variables are, if it has a forall of its own, and at types
-- yet to be found for those it hides, if it hides some. Nothing is left of
-- the newtype where the program runs. A newtype whose type is not known is
-- one around the type the expression is found to have, or the type it is
-- said to have, as in @newtype (e :: forall a. a -> a)@.
rho context typex Semantic.Wrap {startPosition, wrapped} =
  Anonymous.wanted typex >>= \case
    Just (Prelude.False, inner) -> check context inner wrapped
    Just (Prelude.True, inner) ->
      Unify.quantified inner >>= \case
        Just ForallOver {parameters, result} -> do
          witnesses <- Unify.freshes parameters
          check context (instanced witnesses result) wrapped
        Nothing -> check context inner wrapped
    Nothing -> case wrapped of
      Semantic.Annotation {annotation} -> do
        annotation <- Annotation.checkAnnotation context annotation
        let inner = Type.Substitute.logical (Forall.quantified (Forall.simplify annotation))
        Unify.unify context startPosition typex (Anonymous.around inner)
        check context inner wrapped
      _ -> do
        inner <- Unify.fresh Core.typex
        Unify.unify context startPosition typex (Anonymous.around inner)
        check context inner wrapped
rho _ _ Semantic.RunSTAlone {startPosition} = badRunSTCall startPosition
rho context typex Semantic.RunST {startPosition, imperative} = do
  let state = Core.Variable (Local.Local 0)
      scheme =
        ForallOver
          { parameters = Strict.Vector.singleton Core.typex,
            constraints = Value {levity = Levity.lazy},
            equations = Strict.Vector.empty,
            result = Core.Constructor Type2.ST # state # Shift0.map Shift0.Shift typex
          }
  -- It is given to runST, which is not linear in what it is given.
  imperative <- generalize (Linear.scaledMany context) startPosition scheme imperative
  pure $ do
    imperative <- imperative
    pure Solved.RunST {startPosition, imperative}
-- Only the checker makes these.
rho _ _ Semantic.Generalized {} = error "an expression the resolver does not make"
rho _ _ Semantic.Saturated {} = error "an expression the resolver does not make"
rho _ _ Semantic.Uncurried {} = error "an expression the resolver does not make"
rho _ _ Semantic.Evaluated {} = error "an expression the resolver does not make"
rho _ _ Semantic.EvaluatedAt {} = error "an expression the resolver does not make"
rho context typex Semantic.Negate {startPosition, negative} = do
  evidence <- Unify.constrain context startPosition Type2.Num typex
  -- It is given to negate, which is not linear in what it is given.
  negative <- check (Linear.scaledMany context) typex negative
  pure $ do
    evidence <- Unify.solveEvidence context startPosition evidence
    negative <- negative
    pure
      Solved.Negate
        { startPosition,
          evidence = Solved evidence,
          negative
        }
