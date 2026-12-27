{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- Checking an instance: its header, which says its parameters and what it
-- requires, and its methods, each against the class's type for it at the
-- instance's type. A method the instance leaves out is the class's default;
-- in an instance from a @deriving@ clause, the methods that are derived are
-- made by the modules under @Semantic.Check.Derive@. What such an instance
-- requires, when nothing says, is worked out from what the type holds.
module Semantic.Check.Go.InstanceDefinition2 where

import qualified Core.Tree.Type as Levity (lazy)
import Control.Monad (filterM, foldM)
import Control.Monad.ST (ST)
import qualified Core.Builtin as Builtin
import Core.Substitute (Category (SubstituteLocal))
import qualified Core.Substitute as Substitute
import qualified Core.Tree.Class as Core.Class
import Core.Tree.ClassExtra (ClassExtra (..))
import qualified Core.Tree.Constraint as Core (Constraint, ConstraintF (..))
import qualified Core.Tree.Constraint as Core.Constraint (argument)
import qualified Core.Tree.Constraints as Core.Constraints (ConstraintsF (..), simplify)
import qualified Core.Tree.Constructor as Core.Constructor (Asked (..), Constructor, ConstructorF (..), Shape (..), inParameters)
import qualified Core.Tree.Data as Core.Data (Data (..), DefinitionF (..))
import qualified Core.Tree.Entry as Core.Entry (EntryF (..))
import qualified Core.Tree.Data as Core (Data)
import qualified Core.Tree.Evidence as Core (Evidence)
import qualified Core.Tree.Evidence as Core.Evidence
import Core.Tree.EvidenceSet (EvidenceSet (..))
import Core.Tree.Forall (ForallOver)
import qualified Core.Tree.Forall as Core (ForallOver (..), both)
import qualified Core.Tree.Instanciation as Core (StrategyF (..))
import qualified Core.Tree.Instanciation as Core.Instanciation
import Core.Tree.Type ((#), (-#>))
import qualified Core.Tree.Type as Core (Type, TypeF, typeWith, universe)
import qualified Core.Tree.Type as Core.Type
import Core.Tree.TypeDeclaration (assumeClass, assumeData)
import qualified Core.Tree.TypeDeclarationExtra as Extra
import qualified Core.Tree.TypeLambda as Core (TypeLambdaOver (..))
import qualified Core.Type.Substitute as Substitute.Type
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (toList)
import qualified Data.Map as Map
import Data.STRef (modifySTRef, newSTRef, readSTRef)
import Data.Functor.Identity (Identity (..))
import Data.Traversable (for)
import qualified Data.Vector.Strict as Strict
import qualified Data.Strict.Maybe as Strict.Maybe (Maybe (..))
import qualified Data.Vector.Strict as Strict.Vector
import Data.Void (Void)
import Error (cannotDerive, cyclicalTypeChecking, strictDeclaration)
import qualified Graph.Topological as Topological
import qualified Semantic.Check.Binding.Type as TypeBinding
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Context as Context
import qualified Semantic.Check.Derive.Bounded as Bounded
import qualified Semantic.Check.Derive.Enum as Enum
import qualified Semantic.Check.Derive.Eq as Eq
import qualified Semantic.Check.Derive.Functor as Functor
import qualified Semantic.Check.Derive.Ix as Ix
import qualified Semantic.Check.Derive.Read as Read
import qualified Semantic.Check.Derive.Ord as Ord
import qualified Semantic.Check.Derive.Show as Show
import qualified Semantic.Check.Go.Constraints as Unsolved.Constraints (check)
import qualified Semantic.Check.Parameters as Parameters
import Semantic.Check.Go.Definition4 (Solve (..))
import qualified Semantic.Check.Mask as Mask
import qualified Semantic.Check.Scheme as Core.Scheme
import qualified Semantic.Check.Go.Definition as Definition
import qualified Semantic.Check.Scheme as Scheme
import qualified Semantic.Check.Go.Type as Unsolved.Type (check)
import qualified Semantic.Check.Temporary.TypePattern as Unsolved (TypePattern (..), augment, solve)
import qualified Semantic.Index.Evidence as Evidence
import qualified Semantic.Index.Evidence0 as Evidence0
import qualified Semantic.Index.Local as Local
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Table.Type as Table.Type
import qualified Semantic.Index.Type as Type (Index)
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Label.Go.Type as Type (label)
import Semantic.Layout (Group)
import Semantic.Scope (Environment (..), Local, Singleton (Singleton))
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Combinators.Implicit (Implicit (Resolve))
import qualified Semantic.Tree.Combinators.Implicit as Implicit
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import qualified Semantic.Tree.Combinators.Inferred as Inferred (get)
import qualified Semantic.Tree.Constraint as Semantic (Constraint (..))
import Semantic.Tree.Constraints (Constraints (Constraints, Lazy))
import Semantic.Tree.InstanceDefinition (InstanceDefinition (..))
import Semantic.Tree.InstanceDefinition2 (Annotation (..), Header (..), InstanceDefinition2 (..))
import Semantic.Tree.MethodConcrete (Auto, MethodConcrete (..))
import qualified Semantic.Tree.Type as Type (Synonym (..), Type (..))
import Semantic.Tree.TypePattern (TypePattern (..))
import qualified Semantic.Unify as Unify
import qualified Semantic.Unify.Builtin as Unify.Builtin (constrain)
import Syntax.Position (Position)
import qualified Syntax.Printer as Printer
import qualified Syntax.Tree.Type as Syntax.Type
import Prelude hiding (head)

data Key scope
  = Data
      { index1 :: !(Type2.Index scope),
        head1 :: !(Type.Index scope)
      }
  | Class
      { index2 :: !(Type.Index scope),
        head2 :: !(Type2.Index scope)
      }

keyIndex :: Key scope -> Type2.Index scope
keyIndex = \case
  Data {index1} -> index1
  Class {index2} -> Type2.Index index2

keyHead :: Key scope -> Type2.Index scope
keyHead = \case
  Data {head1} -> Type2.Index head1
  Class {head2} -> head2

-- |
-- What an instance of a class for a type requires, when nothing says: when
-- it is asked for in a @deriving@ clause. It requires what it takes to have
-- the class for everything the type holds. That is found by going through
-- what the type holds: where that is a type variable of the type's, given
-- anything or nothing, the class is required of it; where it is another
-- type, what the instance for that type requires is gone through in turn;
-- and the type itself is passed over, since what it requires is what is
-- being found.
--
-- A constructor that says what type it makes has types in variables of its
-- own. Those it gives the type it makes bare are the type's parameters
-- there, and what it holds is read that way. What is required of any other
-- has to be what the constructor requires of it, whose evidence a value
-- holds, and what the constructor requires of a parameter is not required
-- again. Nothing is found for a type with a constructor whose types cannot
-- be read so, or that says two types are the same.
requirements ::
  forall s scope.
  Context s (Local ':+ scope) ->
  Type2.Index scope ->
  Type2.Index scope ->
  Core.Data.Data scope ->
  ST s (Maybe [Core.Constraint scope])
requirements Context {typeEnvironment} derived self Core.Data.Data {parameters = typeParameters, definition = Core.Data.Definition {constructors}} =
  case traverse (piece (length typeParameters)) (toList constructors) of
    Nothing -> pure Nothing
    Just pieces -> do
      found <- for pieces $ \(types, provided) -> do
        found <- within [(shift derived, shift self)] (shift derived) (expand (length typeParameters) types)
        asked <- pure [Core.Constraint {classx, head = place, arguments = Strict.Vector.empty} | (classx, place) <- provided]
        provided <- concat <$> traverse entailed provided
        let had Core.Constraint {classx, head, arguments} = null arguments && (classx, head) `elem` provided
            kept constraint@Core.Constraint {head}
              | head < length typeParameters = Just constraint
              | otherwise = Nothing
            -- Derived code that looks at the evidence a value holds needs
            -- nothing the constructor requires: derived code that does not
            -- has it from the instance, and code that makes the
            -- constructor needs what the constructor requires as well.
            needed
              | holding = filter (not . had) found
              | making = asked ++ found
              | otherwise = found
        pure (traverse kept needed)
      pure (once [] . reverse . concat <$> sequence found)
  where
    -- A class of types that take an argument is had for everything the
    -- type holds by having it for the types its last parameter is the last
    -- argument of.
    functorial = derived `elem` [Type2.Functor, Type2.Foldable, Type2.Traversable]
    -- The classes whose derived code looks at a value with the evidence it
    -- holds, and those whose derived code makes a value with a constructor.
    holding = derived `elem` [Type2.Show, Type2.Eq, Type2.Ord]
    making = derived `elem` [Type2.Read, Type2.Bounded, Type2.Enum, Type2.Ix, Type2.Functor, Type2.Traversable]
    expand :: Int -> [Core.Type (Local ':+ scope')] -> [Core.Type (Local ':+ scope')]
    expand count types = do
      typex <- types
      if functorial
        then Functor.inner (count - 1) typex
        else [typex]
    -- The types of what a type holds, in the type's own parameters, if
    -- they can be read in them alone.
    held :: Core.Data.Data scope' -> Maybe [Core.Type (Local ':+ scope')]
    held Core.Data.Data {parameters = typeParameters, definition = Core.Data.Definition {constructors}} = do
      let count = length typeParameters
          plain (types, provided) = null provided && all (all (< count) . variablesOf) types
      pieces <- traverse (piece count) (toList constructors)
      if all plain pieces
        then Just (expand count (concatMap fst pieces))
        else Nothing
    -- What a constructor holds, as types in the type's parameters, of which
    -- there are as many as given, and after them the constructor's own
    -- variables that the type it makes is not given bare; and what the
    -- constructor requires of a variable, by its place there.
    piece ::
      Int ->
      Core.Constructor.Constructor (Local ':+ scope') ->
      Maybe ([Core.Type (Local ':+ scope')], [(Type2.Index scope', Int)])
    piece count Core.Constructor.Constructor {entries, shape} = do
      let types =
            [ Shift.map (Shift.Unshift $ error "a type variable that nothing binds") result
            | Core.Entry.Entry {entry = Core.ForallOver {parameters, constraints = Core.Constraints.Value {}, result}} <- toList entries,
              null parameters
            ]
      case shape of
        Core.Constructor.Ordinary -> Just (types, [])
        Core.Constructor.Indexed {asked, equated}
          | null equated ->
              Just
                ( rename <$> types,
                  [ (Type2.unlocal classx, place)
                  | Core.Constructor.Asked {classx, subject} <- toList asked,
                    Core.Type.Variable (Local.Local place) <- [rename subject]
                  ]
                )
          | otherwise -> Nothing
          where
            rename = Core.Constructor.inParameters count shape
    -- The type's own variables in a type.
    variablesOf :: Core.Type (Local ':+ scope') -> [Int]
    variablesOf = \case
      Core.Type.Variable (Local.Local index) -> [index]
      Core.Type.Call function argument -> variablesOf function ++ variablesOf argument
      Core.Type.Function _ argument result -> variablesOf argument ++ variablesOf result
      Core.Type.Type universe -> variablesOf universe
      _ -> []
    -- What is had where a class is had of a variable: the class, and what
    -- it requires in turn of the same variable.
    entailed :: (Type2.Index scope, Int) -> ST s [(Type2.Index scope, Int)]
    entailed (classx, place) = do
      Core.Class.Class {constraints} <- do
        let get index = assumeClass <$> TypeBinding.content (typeEnvironment Table.Type.! index)
        Builtin.index pure get (shift classx)
      more <-
        for [super | Core.Constraint {classx = super, arguments} <- toList constraints, null arguments] $ \super ->
          entailed (Type2.unlocal super, place)
      pure ((classx, place) : concat more)
    -- Each thing that is required, once, and the last time it was found.
    -- There are thousands for a type that holds many types, most of them
    -- the same, and going through them is not as deep as they are many:
    -- what has been kept is looked at before the next is gone on to.
    once kept = \case
      [] -> kept
      constraint : rest
        | any (same constraint) kept -> once kept rest
        | otherwise -> once (constraint : kept) rest
    same
      Core.Constraint {classx = class1, head = head1, arguments = arguments1}
      Core.Constraint {classx = class2, head = head2, arguments = arguments2} =
        class1 == class2 && head1 == head2 && arguments1 == arguments2
    spine typex arguments = case typex of
      Core.Type.Call function argument -> spine function (argument : arguments)
      _ -> (typex, arguments)
    -- What having a class for each of some types requires. The pairs of a
    -- class and a type are the instances that are being worked out: one of
    -- them requires nothing more than is found already.
    within ::
      [(Type2.Index (Local ':+ scope), Type2.Index (Local ':+ scope))] ->
      Type2.Index (Local ':+ scope) ->
      [Core.Type (Local ':+ scope)] ->
      ST s [Core.Constraint scope]
    within visiting asked types = concat <$> traverse (simplify visiting asked) types
    simplify ::
      [(Type2.Index (Local ':+ scope), Type2.Index (Local ':+ scope))] ->
      Type2.Index (Local ':+ scope) ->
      Core.Type (Local ':+ scope) ->
      ST s [Core.Constraint scope]
    simplify visiting asked typex = case spine typex [] of
      (Core.Type.Variable (Local.Local head), arguments) ->
        pure [Core.Constraint {classx = Type2.unlocal asked, head, arguments = Strict.Vector.fromList arguments}]
      (Core.Type.Constructor head, arguments)
        | (asked, head) `elem` visiting -> pure []
        | Just TypeBinding.Requires {clause, prerequisites} <- instanceOf asked head -> do
            -- An instance that a deriving clause asks for requires what
            -- its own type holds requires, and that is gone through here
            -- rather than asked of it: two types may each hold the other.
            other <- if clause then content head else pure Nothing
            case other >>= held of
              Just types ->
                within
                  ((asked, head) : visiting)
                  asked
                  (Substitute.Type.substitute (Strict.Vector.fromList arguments) <$> types)
              _ -> do
                Core.ForallOver {constraints = required} <- prerequisites
                case required of
                  Core.Constraints.Value {} -> pure []
                  Core.Constraints.Constraints wanted _ ->
                    fmap concat $ for (toList wanted) $ \constraint@Core.Constraint {classx = next} ->
                      simplify
                        visiting
                        next
                        (Substitute.Type.substitute (Strict.Vector.fromList arguments) (Core.Constraint.argument constraint))
        | otherwise -> do
            -- An instance that is built in says what it requires by asking
            -- for it.
            collected <- newSTRef []
            let record next typex = do
                  more <- simplify visiting next typex
                  modifySTRef collected (++ more)
            Unify.Builtin.constrain (pure ()) () (const ()) record asked head arguments
            readSTRef collected
      _ -> pure []
    -- The declaration of a type, if it is one a program declares.
    content :: Type2.Index (Local ':+ scope) -> ST s (Maybe (Core.Data.Data (Local ':+ scope)))
    content = \case
      Type2.Index index -> Just . assumeData <$> TypeBinding.content (typeEnvironment Table.Type.! index)
      _ -> pure Nothing
    instanceOf asked head
      | Type2.Index index <- asked,
        TypeBinding.TypeBinding {classInstances} <- typeEnvironment Table.Type.! index,
        Just instancex <- Map.lookup head classInstances =
          Just instancex
      | Type2.Index index <- head,
        TypeBinding.TypeBinding {dataInstances} <- typeEnvironment Table.Type.! index,
        Just instancex <- Map.lookup asked dataInstances =
          Just instancex
      | otherwise = Nothing

checkHeader ::
  Position ->
  Key scope ->
  (f (ST s) -> Context s scope) ->
  Header Resolve scope ->
  Topological.Formula f s (Header Check scope)
checkHeader position key information Header {parameters, prerequisites, lenient} =
  Topological.Formula
    { cycle = cyclicalTypeChecking position,
      run = \declarations -> do
        let context = information declarations
            outer = context
            fresh TypePattern {name, position} = do
              level <- Unify.fresh Core.universe
              typex <- Unify.fresh (Core.typeWith level)
              pure
                Unsolved.TypePattern
                  { name,
                    kind = Strict.Maybe.Nothing,
                    typex,
                    position
                  }
        parameters <- traverse fresh parameters
        context <- pure $ Unsolved.augment parameters context
        indexKind <- Context.lookupKind position context (shift $ keyIndex key)
        headKind <- Context.lookupKind position context (shift $ keyHead key)
        universe <- Unify.fresh Core.universe
        target <- Unify.fresh (Core.typeWith universe)
        let types = [Substitute.Type.shift typex | Unsolved.TypePattern {typex} <- toList parameters]
            headKind' = foldr (-#>) target types
        Unify.unify context position headKind' headKind
        Unify.unify context position (target -#> Core.Type.Constraint) indexKind

        -- An instance from a deriving clause requires the class of each
        -- parameter, but only of those it can be asked of: the ones whose
        -- kind can be the kind the class takes. A parameter that stands
        -- for a stage or a scope, or for a type that takes arguments, is
        -- left out.
        prerequisites <- case prerequisites of
          Constraints wanted | lenient -> do
            let fits = \case
                  Semantic.Constraint {head} ->
                    Unify.alike (Substitute.Type.shift (Unsolved.typex (parameters Strict.Vector.! head))) target
                  Semantic.Equality {} -> pure True
                  Semantic.Parameter {} -> error "a parameter in an instance's context, which is not parsed"
            kept <- filterM fits (toList wanted)
            pure $ case kept of
              [] -> Lazy
              _ -> Constraints (Strict.Vector.fromList kept)
          _ -> pure prerequisites
        -- That two types are the same is taken out of what is required: it
        -- needs no evidence.
        case prerequisites of
          Constraints {} -> pure ()
          Lazy -> pure ()
          _ -> strictDeclaration position
        let (classes, equalities) = case prerequisites of
              Lazy -> (Lazy, [])
              Constraints wanted ->
                ( case [constraint | constraint@Semantic.Constraint {} <- toList wanted] of
                    [] -> Lazy
                    classes -> Constraints (Strict.Vector.fromList classes),
                  [(left, right) | Semantic.Equality {left, right} <- toList wanted]
                )
              levity -> (levity, [])
        prerequisites <- Unsolved.Constraints.check context classes
        equated <- for equalities $ \(left, right) -> do
          universe <- Unify.fresh Core.universe
          kind <- Unify.fresh (Core.typeWith universe)
          left <- Unsolved.Type.check context kind left
          right <- Unsolved.Type.check context kind right
          pure $ do
            left <- left
            right <- right
            pure (left, right)
        parameters <- Unify.runSolve $ traverse (Unsolved.solve outer) parameters
        prerequisites <- Unify.runSolve prerequisites
        equated <- Unify.runSolve $ sequence equated
        -- An instance from a deriving clause requires what it takes to
        -- have the class for everything the type holds, if that can be
        -- found.
        found <-
          if lenient
            then do
              let Context {typeEnvironment} = outer
              datax <- do
                let get index = assumeData <$> TypeBinding.content (typeEnvironment Table.Type.! index)
                Builtin.index pure get (keyHead key)
              requirements context (keyIndex key) (keyHead key) datax
            else pure Nothing
        let needed = case found of
              Just [] -> Core.Constraints.Value {levity = Levity.lazy}
              Just constraints -> Core.Constraints.Constraints (Strict.Vector.fromList constraints) Strict.Vector.empty
              Nothing -> Core.Constraints.simplify prerequisites
        pure
          Header
            { parameters,
              prerequisites,
              equated = Strict.Vector.fromList equated,
              needed = Solved needed,
              lenient
            }
    }

data Source origin scope where
  Manual :: Source origin scope
  -- `Core.Data` may be undefined. This, however, should never happen for
  -- `deriving` clauses that are not orphans.
  Derive ::
    !(Type2.Index scope) ->
    !(Type2.Index scope) ->
    Core.Data scope ->
    Source Auto scope

data Method s scope = Method
  { position :: Position,
    context :: Context s (Local ':+ scope),
    base :: Core.Type (Local ':+ scope),
    self :: Core.Evidence (Local ':+ scope),
    extra :: Unify.Solve s (ClassExtra scope)
  }

checkMethod ::
  Method s scope ->
  Source origin scope ->
  Int ->
  ForallOver Core.TypeF Void (Local ':+ scope) ->
  MethodConcrete origin Group Resolve (Local ':+ scope) ->
  ST s (Unify.Solve s (MethodConcrete origin Group Check scope))
checkMethod Method {position, context} Manual _ scheme (Definition (Resolve member)) = do
  let Core.ForallOver {parameters, constraints, result} = scheme
      -- An instance binds the parameters the method's scheme names, by
      -- position, as any definition does.
      named = Parameters.named constraints
  result <- pure $ Substitute.Type.logical (Parameters.curried named result)
  context <- Core.Scheme.augmentAnonymous' position scheme Mask.Runtime context
  definition <- Definition.checkNaming context (length named) result member
  pure $ do
    result <- definition
    pure $
      Definition $
        Implicit.Check
          Core.TypeLambdaOver
            { parameters,
              constraints,
              result
            }
checkMethod Method {context, position} (Derive Type2.Eq typeIndex datax) index _ _
  | Method.Equal <- toEnum index = Eq.equal context position typeIndex datax
checkMethod Method {context, position} (Derive Type2.Ord typeIndex datax) index _ _
  | Method.Compare <- toEnum index = Ord.compare context position typeIndex datax
checkMethod Method {context, position} (Derive Type2.Enum typeIndex datax) index _ _
  | Method.FromEnum <- toEnum index = Enum.fromEnum context position typeIndex datax
checkMethod Method {context, position} (Derive Type2.Enum typeIndex datax) index _ _
  | Method.ToEnum <- toEnum index = Enum.toEnum context position typeIndex datax
checkMethod Method {context, position, self} (Derive Type2.Enum typeIndex datax) index _ _
  | Method.EnumFrom <- toEnum index = Enum.enumFrom context position self typeIndex datax
checkMethod Method {context, position, self} (Derive Type2.Enum typeIndex datax) index _ _
  | Method.EnumFromThen <- toEnum index = Enum.enumFromThen context position self typeIndex datax
checkMethod Method {context, position} (Derive Type2.Bounded typeIndex datax) index _ _ =
  case toEnum index of
    Method.MinBound -> Bounded.minBound context position typeIndex datax
    Method.MaxBound -> Bounded.maxBound context position typeIndex datax
checkMethod Method {context, position} (Derive Type2.Show typeIndex datax) index _ _
  | Method.ShowsPrec <- toEnum index = Show.showsPrec context position typeIndex datax
checkMethod Method {context, position} (Derive Type2.Ix typeIndex datax) index _ _
  | Just derived <- case toEnum index of
      Method.IxRange -> Just Ix.range
      Method.IxIndex -> Just Ix.index
      Method.IxInRange -> Just Ix.inRange
      Method.IxRangeSize -> Nothing =
      derived context position typeIndex datax
checkMethod Method {context, position} (Derive Type2.Read typeIndex datax) index _ _
  | Method.ReadsPrec <- toEnum index = Read.readsPrec context position typeIndex datax
checkMethod Method {context, position} (Derive Type2.Functor typeIndex datax) index scheme _
  | Method.Fmap <- toEnum index = Functor.fmap context position typeIndex datax scheme
checkMethod Method {context, position} (Derive Type2.Foldable typeIndex datax) index scheme _
  | Method.Foldr <- toEnum index = Functor.foldr context position typeIndex datax scheme
checkMethod Method {context, position} (Derive Type2.Traversable typeIndex datax) index scheme _
  | Method.Traverse <- toEnum index = Functor.traverse context position typeIndex datax scheme
checkMethod Method {context, position, base, self, extra} source index scheme Generated {} = do
  case source of
    Manual -> pure ()
    Derive classx datax _ -> case classx of
      Type2.Eq -> pure ()
      Type2.Ord -> pure ()
      Type2.Enum -> pure ()
      Type2.Show -> pure ()
      Type2.Functor -> pure ()
      Type2.Foldable -> pure ()
      Type2.Traversable -> pure ()
      Type2.Ix -> pure ()
      Type2.Read -> pure ()
      _ ->
        let labelContext = Context.label context
            resolve =
              Type.Call
                { startPosition = (),
                  function =
                    Type.Constructor
                      { startPosition = (),
                        constructorPosition = (),
                        constructor = shift classx,
                        synonym = Type.NoSynonym
                      },
                  argument =
                    Type.Constructor
                      { startPosition = (),
                        constructorPosition = (),
                        constructor = shift datax,
                        synonym = Type.NoSynonym
                      }
                }
            syntax = Type.label labelContext resolve
            text = Printer.build $ Syntax.Type.print syntax
         in cannotDerive position text
  pure $ do
    let Core.ForallOver {parameters, constraints} = scheme
    defaultx <- do
      ClassExtra {defaults} <- extra
      pure $
        Core.TypeLambdaOver
          { parameters,
            constraints,
            result = defaults Strict.Vector.! index
          }
    let typeReplacements = Substitute.Types $ Strict.Vector.singleton base
        evidenceReplacements = Substitute.Evidences $ Strict.Vector.singleton self
        category = SubstituteLocal Shift.Shift typeReplacements evidenceReplacements
    pure $ Generated $ Solved $ Substitute.map category defaultx

-- |
-- A method of an instance, as it is checked: inside the type variables of
-- the method's own type. Where it was written, the type variables in scope
-- were the instance's parameters, and those are what its types still mean:
-- the method's own variables come between, and it has no names for them.
inside :: MethodConcrete origin Group Resolve scope -> MethodConcrete origin Group Resolve (Local ':+ scope)
inside = \case
  Definition definition -> Definition (shift definition)
  generated@Generated {} -> shift generated

checkBody ::
  (Monad solve) =>
  Position ->
  Key scope ->
  Solve solve logical s scope ->
  (declarations (ST s) -> InstanceDefinition2 solve' (ST s) Group Check scope) ->
  (declarations (ST s) -> Context s scope) ->
  (Context s scope -> Type2.Index scope -> Type2.Index scope -> ST s (Source origin scope)) ->
  Strict.Vector (MethodConcrete origin Group Resolve scope) ->
  Topological.Formula declarations s (solve (InstanceDefinition origin Group Check scope))
checkBody position key Solve {solve} reflection information lookup members =
  Topological.Formula
    { cycle = cyclicalTypeChecking position,
      run = \declarations -> do
        let context@Context {typeEnvironment} = information declarations
            index = keyIndex key
            head = keyHead key
        Header {parameters, needed, equated} <- case reflection declarations of
          Standard header ::: _ -> header
          DerivedInstance header ::: _ -> header
        let prerequisites = Inferred.get needed
        Core.Class.Class {constraints, definition = Core.Class.Definition {methods}} <- do
          let get index = assumeClass <$> TypeBinding.content (typeEnvironment Table.Type.! index)
          Builtin.index pure get index
        extra <- do
          let get index = do
                extra <- TypeBinding.extra (typeEnvironment Table.Type.! index)
                pure (Extra.assumeClass <$> extra)
          Builtin.index (pure . pure) get index
        source <- lookup context index head
        let variables =
              Strict.Vector.fromList
                [Core.Type.Variable $ Local.Local i | i <- [0 .. length parameters - 1]]
            base = foldl (#) (shift $ Core.Type.Constructor head) variables
            self = Core.Evidence.Variable {variable = shift variable, instanciation}
              where
                variable = case key of
                  Data {index1, head1} -> Evidence.Direct index1 (Type2.Index head1)
                  Class {index2, head2} -> Evidence.Direct (Type2.Index index2) head2
                instanciation = variables Core.Instanciation.::<> strategy
                strategy = case prerequisites of
                  Core.Constraints.Value {} -> Core.Mono {levity = Core.Type.lazy}
                  Core.Constraints.Constraints prerequisites _ -> Core.Instanciation $ Strict.Vector.fromList $ do
                    i <- [0 .. length prerequisites - 1]
                    pure
                      Core.Evidence.Variable
                        { variable = Evidence.Index (Evidence0.Assumed i),
                          instanciation = Core.Instanciation.monoStrict
                        }
        context <- Scheme.augmentNominalNeeding position (shift <$> parameters) prerequisites Mask.Runtime context
        -- Inside the instance, what it requires to be the same is known to
        -- be the same.
        context <- do
          let known context@Context {equalities} (left, right) = do
                let logical = Substitute.Type.logical . Core.Type.simplify
                learnt <- Unify.refine context position (logical left) (logical right)
                pure context {equalities = learnt ++ equalities}
          foldM known context equated
        {-
          instances where the constraints contain the variable in the non head part
          should not kind check, so we should be able to safely ignore them
          For example:
          > instance (F (a a)) => G (H a)
        -}
        methods <-
          pure $
            let replacements = Substitute.Types $ Strict.Vector.singleton base
                precategory = SubstituteLocal Shift.Shift replacements Singleton
                category = Type.Substitute.lift $ Substitute.over precategory
                substitute Core.ForallOver {parameters, constraints, equations, result} =
                  Core.ForallOver
                    { parameters,
                      -- The parameters a method's scheme names may be of
                      -- the class's type, as what it gives may.
                      constraints = case constraints of
                        Core.Constraints.Constraints required given ->
                          Core.Constraints.Constraints required (Type.Substitute.map category <$> given)
                        value -> value,
                      equations = Core.both (Type.Substitute.map category) <$> equations,
                      result = Type.Substitute.map category result
                    }
             in substitute <$> methods
        evidence <- for constraints $
          \Core.Constraint {classx, arguments} -> case reverse (toList arguments) of
            -- What the class requires of the type given every type that
            -- has the same class. The evidence is a function of the
            -- evidence for that type: it is found for a type nothing is
            -- known of but that it has the class.
            Core.Type.Constructor Type2.Every : before -> do
              let given =
                    flip Core.Constraints.Constraints Strict.Vector.empty $
                      Strict.Vector.singleton
                        Core.Constraint {classx = shift classx, head = 0, arguments = Strict.Vector.empty}
                  kind = Core.Type.typex
              inner <- Core.Scheme.augmentAnonymous position (Strict.Vector.singleton kind) given Strict.Vector.empty Mask.Runtime context
              let parameter = foldl (#) (shift base) (shift <$> reverse before) # Core.Type.Variable (Local.Local 0)
              evidence <- Unify.constrain inner position (shift (shift classx)) (Substitute.Type.logical parameter)
              body <- Unify.runSolve $ Unify.solveEvidence inner position evidence
              pure Core.Evidence.Abstract {count = 1, body}
            _ -> do
              let parameter = foldl (#) base arguments
              evidence <- Unify.constrain context position (shift classx) (Substitute.Type.logical parameter)
              Unify.runSolve $ Unify.solveEvidence context position evidence
        let arguments =
              Method
                { position,
                  context,
                  base,
                  self,
                  extra
                }
        members <- Strict.Vector.izipWithM (checkMethod arguments source) methods (inside <$> members)
        members <- solve $ sequence members
        pure $ do
          members <- members
          pure
            InstanceDefinition
              { evidence = Solved $ EvidenceSet $ evidence,
                members
              }
    }

check ::
  (Monad solve) =>
  Position ->
  Key scope ->
  Solve solve logical s scope ->
  (declarations (ST s) -> InstanceDefinition2 solve' (ST s) Group Check scope) ->
  (declarations (ST s) -> Context s scope) ->
  InstanceDefinition2 Identity Identity Group Resolve scope ->
  InstanceDefinition2 solve (Topological.Formula declarations s) Group Check scope
check position key solve reflection information = \case
  Standard (Identity header) ::: Identity (Identity InstanceDefinition {members}) ->
    Standard (checkHeader position key information header)
      ::: checkBody position key solve reflection information lookup members
    where
      lookup _ _ _ = pure Manual
  DerivedInstance (Identity header) ::: Identity (Identity InstanceDefinition {members}) ->
    DerivedInstance (checkHeader position key information header)
      ::: checkBody position key solve reflection information lookup members
    where
      lookup Context {typeEnvironment} index (Type2.Index head) = do
        datax <- assumeData <$> TypeBinding.content (typeEnvironment Table.Type.! head)
        pure $ Derive index (Type2.Index head) datax
      lookup _ index head = pure $ Derive index head $ error "not user defined data"

solve ::
  InstanceDefinition2 (Unify.Solve s) Identity Group Check scope ->
  Unify.Solve s (InstanceDefinition2 Identity Identity Group Check scope)
solve (annotation ::: Identity definition) = do
  definition <- definition
  pure $ annotation ::: Identity (Identity definition)
