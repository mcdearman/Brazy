-- |
-- The errors the unifier finds (two types that cannot be made the same, a
-- type that would be part of itself, a missing instance, a type that
-- escapes its scope, and so on), and 'abort', which reports one. The types
-- are printed back as syntax, with each unknown in them named
-- @__flexible_@ and a number.
module Semantic.Unify.Error where

import Control.Monad (liftM2)
import Control.Monad.ST (ST)
import qualified Core.Tree.Constraint as Required (ConstraintF (..))
import Core.Tree.Constraints (ConstraintsF (..), ParameterF (..))
import Data.Foldable (toList)
import Core.Tree.Forall (ForallOver (..))
import Core.Tree.Type (TypeF (..))
import Data.Traversable (for)
import qualified Data.Vector.Strict as Strict.Vector (fromList, imap)
import qualified Data.Strict.Maybe as Strict
import Semantic.Tree.Combinators.Inferred (Inferred (Inferred))
import qualified Semantic.Tree.Constraint as Semantic.Constraint (Constraint (..))
import qualified Semantic.Tree.Constraints as Semantic (Constraints (..))
import qualified Semantic.Tree.Scheme as Semantic (Scheme (..))
import Semantic.Tree.TypePattern (TypePattern (..))
import Data.List (nub)
import Data.STRef (STRef, readSTRef)
import qualified Data.Text as Text
import qualified Data.Vector as Vector
import Error
  ( constraintError,
    escapingType,
    maskError,
    occurenceError,
    strictnessMismatch,
    representationError,
    unificationError,
  )
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Context as Context
import qualified Semantic.Check.Mask as Mask
import qualified Semantic.Index.Local as Local
import qualified Semantic.Index.Table.Local as Table.Local
import qualified Semantic.Index.Table.Term as Table.Term
import qualified Semantic.Index.Table.Type as Table.Type
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Label.Binding.Local as Label (LocalBinding (..))
import qualified Semantic.Label.Context as Label (Context (..))
import qualified Semantic.Label.Go.Type as Semantic (label)
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import Semantic.Stage (Equal (..), Resolve)
import Semantic.Tree.Type (Synonym (NoSynonym))
import qualified Semantic.Tree.Type as Semantic (Type (..))
import Semantic.Unify.Generalizable (Collected (..), Collector (..))
import qualified Semantic.Unify.Generalizable as Generalizable
import Semantic.Unify.Type (Box (..), Logical (..), Type, shallow)
import qualified Syntax.Lexer as Lexer
import Syntax.Position (Position)
import qualified Syntax.Printer as Syntax (build)
import qualified Syntax.Tree.Type as Syntax (Type (Call, argument, function, startPosition), print)

collect :: Type s scopes -> ST s [Collected s scopes]
collect = Generalizable.collect (Naming Mask.Inline)

data Error s where
  Unify :: Context s scope -> Type s scope -> Type s scope -> Error s
  -- | Two functions that are the same but that one is given its argument
  -- evaluated, @!a -> b@, and the other is not, @a -> b@.
  Strictness :: Context s scope -> Type s scope -> Type s scope -> Error s
  Occurs :: Context s scope -> STRef s (Box s scope) -> Type s scope -> Error s
  Mismask :: Context s scope -> Type s scope -> Error s
  Constrain :: Context s scope -> Type2.Index scope -> Type s scope -> [Type s scope] -> Error s
  Unshift :: Context s (scope ':+ scopes) -> Type s (scope ':+ scopes) -> Error s
  -- | A type that a constructor hides is part of a type outside the
  -- match on that constructor.
  Escape :: Context s scope -> Type s scope -> Error s

abort :: Position -> Error s -> ST s a
abort position = \case
  Unify context term1 term2 -> do
    -- Two kinds of types are told apart only by how their values are kept.
    small1 <- small term1
    small2 <- small term2
    unsolved <- nub <$> liftM2 (++) (collect term1) (collect term2)
    let labeled = zip unsolved [Local.Local i | i <- [0 ..]]
        temporary = temporaries (length unsolved) context
    term1 <- Syntax.build . Syntax.print . Semantic.label temporary <$> fabricate Shift.Shift labeled term1
    term2 <- Syntax.build . Syntax.print . Semantic.label temporary <$> fabricate Shift.Shift labeled term2
    if small1 && small2
      then representationError position term1 term2
      else unificationError position term1 term2
  Strictness context term1 term2 -> do
    unsolved <- nub <$> liftM2 (++) (collect term1) (collect term2)
    let labeled = zip unsolved [Local.Local i | i <- [0 ..]]
        temporary = temporaries (length unsolved) context
    term1 <- Syntax.build . Syntax.print . Semantic.label temporary <$> fabricate Shift.Shift labeled term1
    term2 <- Syntax.build . Syntax.print . Semantic.label temporary <$> fabricate Shift.Shift labeled term2
    strictnessMismatch position term1 term2
  Occurs context reference term -> do
    unsolved <- nub <$> collect term
    let labeled = zip unsolved [Local.Local i | i <- [0 ..]]
        temporary = temporaries (length unsolved) context
        infinite = case lookup (Collect reference) labeled of
          Nothing -> error "bad occurs lookup"
          Just variable ->
            let ast = Semantic.Variable {startPosition = (), variable}
             in Syntax.build $ Syntax.print $ Semantic.label temporary ast
    term <- Syntax.build . Syntax.print . Semantic.label temporary <$> fabricate Shift.Shift labeled term
    occurenceError position infinite term
  Mismask context term -> do
    unsolved <- nub <$> collect term
    let labeled = zip unsolved [Local.Local i | i <- [0 ..]]
        temporary = temporaries (length unsolved) context
    term <- Syntax.build . Syntax.print . Semantic.label temporary <$> fabricate Shift.Shift labeled term
    maskError position term
  Constrain context classx constructor arguments -> do
    unsolved <- nub . concat <$> traverse collect (constructor : arguments)
    let labeled = zip unsolved [Local.Local i | i <- [0 ..]]
        temporary = temporaries (length unsolved) context
    fabricated <- fmap (Semantic.label temporary) <$> traverse (fabricate Shift.Shift labeled) arguments
    function <- Semantic.label temporary <$> fabricate Shift.Shift labeled (Constructor classx)
    argument <- Semantic.label temporary <$> fabricate Shift.Shift labeled constructor
    let head =
          Syntax.Call
            { startPosition = (),
              function,
              argument
            }
        call function argument =
          Syntax.Call
            { startPosition = (),
              function,
              argument
            }
        term = Syntax.build $ Syntax.print $ foldl call head fabricated
    constraintError position term
  Unshift context term -> do
    unsolved <- nub <$> collect term
    let labeled = zip unsolved [Local.Local i | i <- [0 ..]]
        temporary = temporaries (length unsolved) context
    term <- Syntax.build . Syntax.print . Semantic.label temporary <$> fabricate Shift.Shift labeled term
    escapingType position term
  Escape context term -> do
    unsolved <- nub <$> collect term
    let labeled = zip unsolved [Local.Local i | i <- [0 ..]]
        temporary = temporaries (length unsolved) context
    term <- Syntax.build . Syntax.print . Semantic.label temporary <$> fabricate Shift.Shift labeled term
    escapingType position term
  where
    small :: Type s scope -> ST s Bool
    small typex =
      shallow typex >>= \case
        Type universe ->
          shallow universe >>= \case
            Small _ -> pure True
            _ -> pure False
        _ -> pure False
    temporaries :: Int -> Context s scopes -> Label.Context (Scope.Local ':+ scopes)
    temporaries length context = case Context.label context of
      Label.Context {terms, locals, types} ->
        Label.Context
          { terms = Table.Term.Local terms,
            locals = Table.Local.Local names locals,
            types = Table.Type.Local types
          }
        where
          names = Vector.fromList $ do
            i <- [0 .. length]
            let name = Lexer.variableIdentifier (Text.pack $ "__flexible_" ++ show i)
            pure Label.LocalBinding {name}
    named ::
      [(Collected s scope, Local.Index scope')] ->
      STRef s (Box s scope) ->
      ST s (Semantic.Type () Resolve scope')
    named names reference = case lookup (Collect reference) names of
      Just variable ->
        pure
          Semantic.Variable
            { startPosition = (),
              variable
            }
      Nothing -> error "uncollected variable"
    fabricate ::
      Shift.Category scope scope' ->
      [(Collected s scope, Local.Index scope')] ->
      Type s scope ->
      ST s (Semantic.Type () Resolve scope')
    fabricate category names = fabricateUnder category names category Shift.Id
    -- A type that may be under the variables of a scheme: its indexes are
    -- moved as the first category for them says, and an unknown in it is
    -- made as it is outside and put there as the second says.
    fabricateUnder ::
      Shift.Category scope scope' ->
      [(Collected s scope, Local.Index scope')] ->
      Shift.Category inner inner' ->
      Shift.Category scope' inner' ->
      TypeF (Logical s scope) inner ->
      ST s (Semantic.Type () Resolve inner')
    fabricateUnder category names indexes placed = \case
      Logical (Box reference) ->
        Shift.map placed
          <$> ( readSTRef reference >>= \case
                  Solved typex -> fabricate category names typex
                  Unsolved {} -> named names reference
                  Skolem {} -> named names reference
              )
      Logical (Shift logical) -> Shift.map placed <$> fabricate (category Shift.:. Shift.Shift) names' (Logical logical)
        where
          names' = [(collect, name) | (Reach collect, name) <- names]
      Variable variable ->
        pure $
          Semantic.Variable
            { startPosition = (),
              variable = Shift.map indexes variable
            }
      Constructor constructor ->
        pure $
          Shift.map indexes $
            Semantic.Constructor
              { startPosition = (),
                constructorPosition = (),
                constructor,
                synonym = NoSynonym
              }
      -- An anonymous newtype is written as it is written in a signature.
      Call (Constructor anonymous) argument
        | Just existential <- anonymity anonymous -> do
            inner <- go argument
            pure $ Semantic.Anonymous {startPosition = (), existential, inner}
      Call function argument -> do
        function <- go function
        argument <- go argument
        pure $
          Semantic.Call
            { startPosition = (),
              function,
              argument
            }
      Function multiplicity parameter result -> do
        parameter <- go parameter
        multiplicity <- arrow multiplicity
        result <- go result
        pure $
          Semantic.Function
            { startPosition = (),
              parameter,
              operatorPosition = (),
              multiplicity,
              result
            }
      -- A function whose parameter's scheme is a type at the strict levity
      -- is written as it is written in a signature, @!a -> b@.
      SchemeFunction multiplicity ForallOver {parameters, constraints = Value {levity = Constructor Type2.Strict}, result = held} result
        | null parameters -> do
            parameter <- go (Shift.map (Shift.Unshift $ error "a type variable that nothing binds") held)
            multiplicity <- arrow multiplicity
            result <- go result
            pure $
              Semantic.StrictFunction
                { startPosition = (),
                  parameter,
                  operatorPosition = (),
                  multiplicity,
                  result
                }
      SchemeFunction multiplicity scheme result -> do
        parameterScheme <- fabricateScheme scheme
        multiplicity <- arrow multiplicity
        result <- go result
        pure $
          Semantic.SchemeFunction
            { startPosition = (),
              parameterScheme,
              operatorPosition = (),
              multiplicity,
              result
            }
      Quantified scheme -> do
        scheme <- fabricateScheme scheme
        pure $ Semantic.Quantified {startPosition = (), scheme}
      Type (Small representation) -> do
        representation <- go representation
        pure $ case representation of
          Semantic.Constructor {constructor = Type2.Boxed} -> Semantic.SmallType {startPosition = ()}
          _ -> Semantic.Represented {startPosition = (), representation}
      Type universe -> do
        universe <- go universe
        pure $
          Semantic.Type
            { startPosition = (),
              universe,
              unsupported = Refl
            }
      Constraint -> pure $ Semantic.Constraint {startPosition = ()}
      Small _ -> pure $ Semantic.Small {startPosition = (), unsupported = Refl}
      Large -> pure $ Semantic.Large {startPosition = (), unsupported = Refl}
      Universe -> pure $ Semantic.Universe {startPosition = (), unsupported = Refl}
      Levity -> pure $ Semantic.Levity {startPosition = ()}
      Multiplicity -> pure $ Semantic.Multiplicity {startPosition = ()}
      Representation -> pure $ Semantic.Representation {startPosition = ()}
      where
        go = fabricateUnder category names indexes placed
        -- The multiplicity of an arrow, which is not written for @Many@.
        arrow = \case
          Constructor Type2.MultiplicityMany -> pure Strict.Nothing
          multiplicity -> Strict.Just <$> go multiplicity
        anonymity = \case
          Type2.AnonymousForall -> Just False
          Type2.AnonymousExists -> Just True
          _ -> Nothing
        fabricateScheme ForallOver {parameters, constraints, result = held} = do
          let under = fabricateUnder category names (Shift.Over indexes) (Shift.Shift Shift.:. placed)
              bound index kind = do
                kind <- under kind
                pure
                  TypePattern
                    { position = (),
                      name = Lexer.variableIdentifier (Text.pack $ "__bound_" ++ show index),
                      kind = case kind of
                        Semantic.SmallType {} -> Strict.Nothing
                        _ -> Strict.Just kind,
                      typex = Inferred
                    }
          parameters <- sequence $ Strict.Vector.imap bound parameters
          constraints <- case constraints of
            Value {levity = Constructor Type2.Lazy} -> pure Semantic.Lazy
            Value {levity = Constructor Type2.Strict} -> pure Semantic.Strict
            Value {levity} -> do
              levity <- go levity
              pure Semantic.Value {levity}
            Constraints required given -> do
              classes <- for (toList required) $ \Required.Constraint {classx, head, arguments} -> do
                arguments <- traverse under arguments
                pure Semantic.Constraint.Constraint {startPosition = (), classx = Shift.map indexes classx, head, arguments}
              -- A parameter is written with its name and its own scheme,
              -- which is written as a scheme where a type goes is.
              parameters <- for (toList given) $ \Parameter {name, scheme} ->
                under (Quantified scheme) >>= \case
                  Semantic.Quantified {scheme = Semantic.Scheme {startPosition, parameters, constraints, result}} ->
                    pure
                      Semantic.Constraint.Parameter
                        { startPosition = (),
                          name,
                          -- One with no variables of its own is written
                          -- without a forall, as it is in a signature.
                          scheme = Semantic.Scheme {startPosition, implicit = null parameters, parameters, constraints, result}
                        }
                  _ -> error "a scheme written as something else"
              pure $ Semantic.Constraints $ Strict.Vector.fromList (classes ++ parameters)
          held <- under held
          pure
            Semantic.Scheme
              { startPosition = (),
                implicit = False,
                parameters,
                constraints,
                result = held
              }
