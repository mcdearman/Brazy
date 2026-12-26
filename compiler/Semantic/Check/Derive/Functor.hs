{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- @Functor@, @Foldable@ and @Traversable@, derived. Each goes through what
-- each constructor holds, and finds where the type's last parameter is in
-- it: not at all, the whole of it, or the last argument of a type that does
-- not otherwise mention it, which is gone through by that type's own
-- instance. What is done to a field is a function of its own, of the
-- function the method is given and then of the field.
module Semantic.Check.Derive.Functor
  ( inner,
    fmap,
    foldr,
    traverse,
  )
where

import qualified Core.Tree.Type as Levity (lazy, strict)
import {-# SOURCE #-} qualified Builtin.Applicative as Applicative
import {-# SOURCE #-} qualified Builtin.Foldable as Foldable
import {-# SOURCE #-} qualified Builtin.Functor as Functor
import {-# SOURCE #-} qualified Builtin.Traversable as Traversable
import Control.Monad.ST (ST)
import Core.Temporary.Definition (Definition (..))
import qualified Core.Temporary.Definition as Definition
import Core.Temporary.Function (Function (..))
import Semantic.Tree.Pattern (Bindings (..), Failable (..), Pattern (..))
import qualified Semantic.Tree.Pattern as Pattern
import qualified Data.Map as Map
import Core.Temporary.RightHandSide (RightHandSide (..))
import Core.Tree.Class (Class)
import qualified Core.Tree.Class as Class
import qualified Core.Tree.Constructor as Core.Constructor
import Core.Tree.Data (Data)
import qualified Core.Tree.Data as Core.Data
import qualified Core.Tree.Entry as Core.Entry
import Core.Tree.Evidence (Evidence, EvidenceF (..))
import Core.Tree.Expression (Expression)
import qualified Core.Tree.Expression as Expression
import Core.Tree.Forall (ForallOver (..))
import Core.Tree.Instanciation (Instanciation, InstanciationF (..), StrategyF (..))
import Core.Tree.Statements (Statements (Bottom))
import qualified Core.Tree.Type as Core
import Core.Tree.TypeLambda (TypeLambdaOver (..))
import Data.Foldable (toList)
import Data.List.Reverse (List (Nil))
import Data.Text.Lazy.Builder (fromString)
import qualified Data.Vector.Strict as Strict.Vector
import Data.Void (Void)
import Error (cannotDerive)
import Semantic.Check.Instanciate.Constructor (ConstructorInstance (..))
import qualified Semantic.Check.Instanciate.Constructor as ConstructorInstance
import Semantic.Check.Context (Context)
import Semantic.Check.Instanciate.Data (DataInstance (..))
import Semantic.Check.Instanciate.Entry (EntryInstance (..))
import Semantic.Tree.Info.Constructor (ConstructorInfo)
import Semantic.Check.Simple.Data (instanciateApart)
import qualified Semantic.Check.Temporary.ConstructorInfo as ConstructorInfo
import qualified Semantic.Check.Temporary.Pattern as Apart (within)
import Data.List (zipWith4)
import qualified Semantic.Index.Constructor as Constructor (Index (..))
import qualified Semantic.Index.Evidence as Index.Evidence
import qualified Semantic.Index.Evidence0 as Evidence0
import qualified Semantic.Index.Local as Local
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..), Local)
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import Semantic.Stage (Check)
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import Semantic.Tree.MethodConcrete (Auto, MethodConcrete (Generated))
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)
import Prelude hiding (fmap, foldr, traverse)
import qualified Prelude

-- |
-- Where the last parameter is in what a constructor holds.
data Shape evidence
  = -- | It is not there.
    Fixed
  | -- | It is the whole of it.
    Whole
  | -- | It is the last argument of a type, whose instance it is gone
    -- through by: the evidence for that.
    Inside evidence (Shape evidence)

each :: (Applicative f) => (a -> f b) -> Shape a -> f (Shape b)
each f = \case
  Fixed -> pure Fixed
  Whole -> pure Whole
  Inside evidence rest -> Inside <$> f evidence <*> each f rest

shifted :: Shape (Evidence scope) -> Shape (Evidence (scope' ':+ scope))
shifted = \case
  Fixed -> Fixed
  Whole -> Whole
  Inside evidence rest -> Inside (shift evidence) (shifted rest)

-- |
-- Where a parameter is in a type that is in terms of the type's own
-- parameters, given by its place among them, with the type as it was
-- given; or why it cannot be gone through.
shape ::
  Position ->
  String ->
  Int ->
  Core.Type (Local ':+ scope) ->
  Unify.Type s scope' ->
  Shape (Unify.Type s scope')
shape position className parameter declared given
  | not (mentions parameter declared) = Fixed
  | Core.Variable (Local.Local index) <- declared, index == parameter = Whole
  | Core.Call function argument <- declared,
    Core.Call _ argument' <- given,
    Core.Call function' _ <- given,
    not (mentions parameter function) =
      Inside function' (shape position className parameter argument argument')
  | otherwise =
      cannotDerive position $
        fromString (className ++ ": the last parameter is in a type it cannot be reached in")

-- |
-- The types whose instances a type's instance goes through, and so
-- requires: the types the last parameter is the last argument of.
inner :: Int -> Core.Type (Local ':+ scope) -> [Core.Type (Local ':+ scope)]
inner parameter declared
  | Core.Call function argument <- declared,
    mentions parameter argument,
    not (mentions parameter function) =
      function : inner parameter argument
  | otherwise = []

mentions :: Int -> Core.Type (Local ':+ scope) -> Bool
mentions parameter = \case
  Core.Variable (Local.Local index) -> index == parameter
  Core.Call function argument -> mentions parameter function || mentions parameter argument
  Core.Function _ argument result -> mentions parameter argument || mentions parameter result
  Core.Type universe -> mentions parameter universe
  _ -> False

-- |
-- What each constructor holds, as the type has it in its own parameters.
declared :: Data scope -> [[Core.Type (Local ':+ scope)]]
declared Core.Data.Data {parameters, definition = Core.Data.Definition {constructors}} =
  [ [ Core.Constructor.inParameters (length parameters) shape $
        Shift.map (Shift.Unshift $ error "a type variable that nothing binds") result
    | Core.Entry.Entry {entry = ForallOver {result}} <- toList entries
    ]
  | Core.Constructor.Constructor {entries, shape} <- toList constructors
  ]

-- |
-- The declarations of a type's constructors.
constructorsOf :: Data scope -> [Core.Constructor.Constructor (Local ':+ scope)]
constructorsOf Core.Data.Data {definition = Core.Data.Definition {constructors}} = toList constructors

-- |
-- A constructor as what is derived sees it: how it is laid out where it is
-- matched on, with the evidence it holds after what it holds, of which there
-- is as much as 'evident' says, and how it is laid out where it is made
-- again, with the evidence the instance has.
data Made scope = Made
  { constructor :: Constructor.Index scope,
    info :: ConstructorInfo scope,
    remade :: ConstructorInfo scope,
    evident :: Int,
    shapes :: [Shape (Evidence scope)]
  }

-- |
-- Whether derived code can make a constructor again with something else
-- for the type's last parameter: what it requires, and what it says is the
-- same, has to be of the type's other parameters alone, which the instance
-- has evidence for. What it requires of the last parameter, or of a type it
-- hides, would need the evidence the value holds, which derived code does
-- not name.
again :: Core.Constructor.Constructor scope' -> Bool
again Core.Constructor.Constructor {shape} = case shape of
  Core.Constructor.Ordinary -> True
  Core.Constructor.Indexed {asked, equated, arguments}
    | null arguments -> True
    | otherwise ->
        let others = [index | Core.Variable (Local.Local index) <- init (toList arguments)]
            final = variables (Strict.Vector.last arguments)
            fits typex = all (`elem` others) (variables typex) && not (any (`elem` final) (variables typex))
         in all (\Core.Constructor.Asked {subject} -> fits subject) asked
              && all (\(left, right) -> fits left && fits right) equated
  where
    variables :: Core.Type scope'' -> [Int]
    variables = \case
      Core.Variable (Local.Local index) -> [index]
      Core.Call function argument -> variables function ++ variables argument
      Core.Function _ argument result -> variables argument ++ variables result
      _ -> []

-- |
-- Each constructor, with where the last parameter is in what it holds and
-- the evidence that is needed to go through it, inside the instance.
made ::
  Context s (Local ':+ scope) ->
  Position ->
  String ->
  -- | Whether what is derived makes each constructor again.
  Bool ->
  Type2.Index scope ->
  Type2.Index scope ->
  Data scope ->
  ST s (Unify.Solve s [Made (Local ':+ scope)])
made context position className making classx typeIndex datax = do
  datay@DataInstance {types, constructors} <- instanciateApart context position (shift datax)
  let parameter = length types - 1
      -- The instance's parameters are the type's, but for its last.
      unify index typex = Unify.unify context position typex (Core.Variable $ Local.Local index)
  sequence_ $ zipWith unify [0 ..] (take parameter (toList types))
  let generate index constructorx@ConstructorInstance {entries} fields declaration = do
        if or [quantified | EntryInstance {quantified} <- toList entries]
          then cannotDerive position $ fromString (className ++ ": a constructor holds something with a forall of its own")
          else pure ()
        if making && not (again declaration)
          then
            cannotDerive position $
              fromString (className ++ ": a constructor requires something of the type's last parameter, or of a type it hides, so derived code could not make it again")
          else pure ()
        inside <- Apart.within context position datay (shift typeIndex) constructorx
        let held = [entry | EntryInstance {entry} <- toList entries]
            found = zipWith (shape position className parameter) fields held
        found <- Prelude.traverse (each (Unify.constrain inside position (shift classx))) found
        -- What the constructor requires is asked of the instance, at the
        -- types it is matched at: none of them is the last parameter.
        laidOut <-
          if making
            then ConstructorInstance.built inside constructorx
            else pure (ConstructorInstance.info constructorx)
        pure $ do
          shapes <- Prelude.traverse (each (Unify.solveEvidence context position)) found
          info <- ConstructorInfo.solve context $ ConstructorInstance.info constructorx
          remade <- ConstructorInfo.solve context laidOut
          pure
            Made
              { constructor = Constructor.Index {typeIndex = shift typeIndex, constructorIndex = index},
                info,
                remade,
                evident = length (ConstructorInstance.asked constructorx),
                shapes
              }
  generated <- sequence $ zipWith4 generate [0 ..] (toList constructors) (declared datax) (constructorsOf datax)
  pure $ sequence generated

-- |
-- A method of a class, at some evidence.
method :: Method.Index scope -> Class scope -> Evidence scope -> Instanciation scope -> Expression scope
method index classx evidence instanciation =
  Expression.Method
    { method = index,
      evidence,
      instanciation,
      constraintCount = Class.info classx
    }

-- |
-- What a constructor holds, matched with nothing more asked of it.
matching :: Made scope -> Pattern () Check scope
matching Made {constructor, info, evident, shapes} =
  Match
    { startPosition = (),
      typex = Solved (Pattern.levityOnly Levity.lazy),
      names = Map.empty,
      instanciation = Solved (Strict.Vector.empty ::<> Mono {levity = Levity.lazy}),
      irrefutable = False,
      match =
        Pattern.Constructor
          { constructorPosition = (),
            constructor,
            patterns = Strict.Vector.replicate (length shapes + evident) Wildcard {startPosition = (), typex = Solved (Pattern.levityOnly Levity.lazy), names = Map.empty, forced = False},
            constructorInfo = Solved info,
            failable = Unused
          }
    }

-- |
-- The method, of the definitions for each constructor, inside the method's
-- own type variables, and what is left when none matches.
generated ::
  ForallOver Core.TypeF Void (Local ':+ scope) ->
  [Definition (Local ':+ (Local ':+ scope))] ->
  Definition (Local ':+ (Local ':+ scope)) ->
  MethodConcrete Auto layout Check scope
generated ForallOver {parameters, constraints} definitions otherwise =
  Generated $
    Solved
      TypeLambdaOver
        { parameters,
          constraints,
          result = Definition.desugar $ Prelude.foldr (<>) otherwise definitions
        }

bottom :: Definition scope
bottom = Definition {definition = Plain {plain = Done {done = Expression.Join {statements = Bottom}}}}

-- |
-- > fmap f (C x1 ... xn) = C (m1 f x1) ... (mn f xn)
fmap ::
  Context s (Local ':+ scope) ->
  Position ->
  Type2.Index scope ->
  Data scope ->
  ForallOver Core.TypeF Void (Local ':+ scope) ->
  ST s (Unify.Solve s (MethodConcrete Auto layout Check scope))
fmap context position typeIndex datax scheme = do
  constructors <- made context position "Functor" True Type2.Functor typeIndex datax
  pure $ do
    constructors <- constructors
    pure $ generated scheme (map (definition . shift') constructors) bottom
  where
    shift' Made {constructor, info, remade, evident, shapes} =
      Made {constructor = shift constructor, info = shift info, remade = shift remade, evident, shapes = map shifted shapes}
    definition constructorx@Made {constructor, remade, shapes} =
      Definition
        { definition =
            Bound
              { levity = Levity.lazy,
                patternx = Pattern.Wildcard {startPosition = (), typex = Solved (Pattern.levityOnly Levity.lazy), names = Map.empty, forced = False},
                body =
                  Bound
                    { levity = Levity.lazy,
                      patternx = shift (matching constructorx),
                      body = Plain {plain = Done {done = built}}
                    }
              }
        }
      where
        built =
          Expression.simplifyConstructorExact
            (shift (shift constructor))
            (shift (shift remade))
            ( Strict.Vector.fromList
                [ shift (shift (mapper fieldShape))
                    `Expression.call` shift (Expression.patternVariable Levity.lazy)
                    `Expression.call` Expression.patternVariableAt' Levity.lazy index
                | (index, fieldShape) <- zip [0 ..] shapes
                ]
            )
    -- \f x -> what f makes of x
    mapper :: Shape (Evidence scope') -> Expression scope'
    mapper = \case
      Fixed -> Expression.lambda $ Expression.lambda Expression.lambdaVariable
      Whole ->
        Expression.lambda $
          Expression.lambda $
            shift Expression.lambdaVariable `Expression.call` Expression.lambdaVariable
      Inside evidence rest ->
        Expression.lambda $
          Expression.lambda $
            method Method.fmap Functor.definition (shift (shift evidence)) (Strict.Vector.empty ::<> Mono {levity = Levity.lazy})
              `Expression.call` (shift (shift (mapper rest)) `Expression.call` shift Expression.lambdaVariable)
              `Expression.call` Expression.lambdaVariable

-- |
-- > foldr f z (C x1 ... xn) = s1 f x1 (s2 f x2 (... (sn f xn z)))
foldr ::
  Context s (Local ':+ scope) ->
  Position ->
  Type2.Index scope ->
  Data scope ->
  ForallOver Core.TypeF Void (Local ':+ scope) ->
  ST s (Unify.Solve s (MethodConcrete Auto layout Check scope))
foldr context position typeIndex datax scheme = do
  constructors <- made context position "Foldable" False Type2.Foldable typeIndex datax
  pure $ do
    constructors <- constructors
    pure $ generated scheme (map (definition . shift') constructors) nothing
  where
    shift' Made {constructor, info, remade, evident, shapes} =
      Made {constructor = shift constructor, info = shift info, remade = shift remade, evident, shapes = map shifted shapes}
    -- A type with no constructors has nothing to fold.
    nothing =
      Definition
        { definition =
            Bound
              { levity = Levity.lazy,
                patternx = Pattern.Wildcard {startPosition = (), typex = Solved (Pattern.levityOnly Levity.lazy), names = Map.empty, forced = False},
                body =
                  Bound
                    { levity = Levity.lazy,
                      patternx = Pattern.Wildcard {startPosition = (), typex = Solved (Pattern.levityOnly Levity.lazy), names = Map.empty, forced = False},
                      body =
                        Bound
                          { levity = Levity.lazy,
                            patternx = Pattern.Wildcard {startPosition = (), typex = Solved (Pattern.levityOnly Levity.lazy), names = Map.empty, forced = False},
                            body = Plain {plain = Done {done = shift (Expression.patternVariable Levity.lazy)}}
                          }
                    }
              }
        }
    definition constructorx@Made {shapes} =
      Definition
        { definition =
            Bound
              { levity = Levity.lazy,
                patternx = Pattern.Wildcard {startPosition = (), typex = Solved (Pattern.levityOnly Levity.lazy), names = Map.empty, forced = False},
                body =
                  Bound
                    { levity = Levity.lazy,
                      patternx = Pattern.Wildcard {startPosition = (), typex = Solved (Pattern.levityOnly Levity.lazy), names = Map.empty, forced = False},
                      body =
                        Bound
                          { levity = Levity.lazy,
                            patternx = shift (shift (matching constructorx)),
                            body = Plain {plain = Done {done = built}}
                          }
                    }
              }
        }
      where
        built =
          Prelude.foldr
            ( \(index, fieldShape) rest ->
                shift (shift (shift (step fieldShape)))
                  `Expression.call` shift (shift (Expression.patternVariable Levity.lazy))
                  `Expression.call` Expression.patternVariableAt' Levity.lazy index
                  `Expression.call` rest
            )
            (shift (Expression.patternVariable Levity.lazy))
            (zip [0 ..] shapes)
    -- \f x rest -> rest, with x folded in front of it by f
    step :: Shape (Evidence scope') -> Expression scope'
    step = \case
      Fixed -> Expression.lambda $ Expression.lambda $ Expression.lambda Expression.lambdaVariable
      Whole ->
        Expression.lambda $
          Expression.lambda $
            Expression.lambda $
              shift (shift Expression.lambdaVariable)
                `Expression.call` shift Expression.lambdaVariable
                `Expression.call` Expression.lambdaVariable
      Inside evidence rest ->
        Expression.lambda $
          Expression.lambda $
            Expression.lambda $
              method Method.foldr Foldable.definition (shift (shift (shift evidence))) (Strict.Vector.empty ::<> Mono {levity = Levity.lazy})
                `Expression.call` ( Expression.lambda $
                                      Expression.lambda $
                                        shift (shift (shift (shift (shift (step rest)))))
                                          `Expression.call` shift (shift (shift (shift Expression.lambdaVariable)))
                                          `Expression.call` shift Expression.lambdaVariable
                                          `Expression.call` Expression.lambdaVariable
                                  )
                `Expression.call` Expression.lambdaVariable
                `Expression.call` shift Expression.lambdaVariable

-- |
-- > traverse f (C x1 ... xn) = pure C <*> t1 f x1 <*> ... <*> tn f xn
--
-- The applicative is the method's own: its evidence is what the method
-- assumes first.
traverse ::
  Context s (Local ':+ scope) ->
  Position ->
  Type2.Index scope ->
  Data scope ->
  ForallOver Core.TypeF Void (Local ':+ scope) ->
  ST s (Unify.Solve s (MethodConcrete Auto layout Check scope))
traverse context position typeIndex datax scheme = do
  constructors <- made context position "Traversable" True Type2.Traversable typeIndex datax
  pure $ do
    constructors <- constructors
    pure $ generated scheme (map (definition . shift') constructors) bottom
  where
    shift' Made {constructor, info, remade, evident, shapes} =
      Made {constructor = shift constructor, info = shift info, remade = shift remade, evident, shapes = map shifted shapes}
    applicative :: Evidence (Local ':+ scope')
    applicative =
      Variable
        { variable = Index.Evidence.Index (Evidence0.Assumed 0),
          instanciation = Strict.Vector.empty ::<> Mono {levity = Levity.strict}
        }
    definition constructorx@Made {constructor, remade, shapes} =
      Definition
        { definition =
            Bound
              { levity = Levity.lazy,
                patternx = Pattern.Wildcard {startPosition = (), typex = Solved (Pattern.levityOnly Levity.lazy), names = Map.empty, forced = False},
                body =
                  Bound
                    { levity = Levity.lazy,
                      patternx = shift (matching constructorx),
                      body = Plain {plain = Done {done = built}}
                    }
              }
        }
      where
        given = shift (shift applicative)
        built =
          foldl
            ( \before (index, fieldShape) ->
                method Method.ap Applicative.definition given (Strict.Vector.empty ::<> Mono {levity = Levity.lazy})
                  `Expression.call` before
                  `Expression.call` ( shift (shift (stepper applicative fieldShape))
                                        `Expression.call` shift (Expression.patternVariable Levity.lazy)
                                        `Expression.call` Expression.patternVariableAt' Levity.lazy index
                                    )
            )
            ( method Method.pure Applicative.definition given (Strict.Vector.empty ::<> Mono {levity = Levity.lazy})
                `Expression.call` Expression.simplifyConstructor (shift (shift constructor)) (shift (shift remade)) 0 Nil
            )
            (zip [0 ..] shapes)
    -- \f x -> x gone through by f, in the applicative
    stepper :: Evidence scope' -> Shape (Evidence scope') -> Expression scope'
    stepper given = \case
      Fixed ->
        Expression.lambda $
          Expression.lambda $
            method Method.pure Applicative.definition (shift (shift given)) (Strict.Vector.empty ::<> Mono {levity = Levity.lazy})
              `Expression.call` Expression.lambdaVariable
      Whole ->
        Expression.lambda $
          Expression.lambda $
            shift Expression.lambdaVariable `Expression.call` Expression.lambdaVariable
      Inside evidence rest ->
        Expression.lambda $
          Expression.lambda $
            method
              Method.traverse
              Traversable.definition
              (shift (shift evidence))
              (Strict.Vector.empty ::<> Instanciation (Strict.Vector.singleton (shift (shift given))))
              `Expression.call` (shift (shift (stepper given rest)) `Expression.call` shift Expression.lambdaVariable)
              `Expression.call` Expression.lambdaVariable
