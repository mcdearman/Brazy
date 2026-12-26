-- |
-- Quick Look, from "A quick look at impredicativity" (Serrano, Hage, Peyton
-- Jones and Vytiniotis), as Brazy does it. Before the arguments of a call
-- are checked one at a time, from the left, each argument that is a
-- variable, given arguments or not, is looked at for its type, and where
-- the function's parameter has a type not worked out yet in a place where
-- the argument's type has a @forall@ of its own, the parameter's type is
-- made that. So in
--
-- > id : ids    -- ids :: [forall a. a -> a]
--
-- the list's element type is known to be @forall a. a -> a@ before @id@ is
-- checked, and @id@ is checked against that, as the paper has it. Nothing
-- else is learnt, and nothing that does not fit is an error here: the
-- arguments are checked after, as before, and that says what is wrong.
--
-- Brazy's unifier already lets a type not worked out yet be one with a
-- @forall@, so this does not decide what is allowed, only the order in
-- which things are found, which for a checker that goes from left to right
-- is what makes @id : ids@ work as well as @ids ++ [id]@.
module Semantic.Check.QuickLook (quickLook) where

import Control.Monad.ST (ST)
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.Forall (ForallOver (..))
import qualified Core.Tree.Type as Core
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (for_, toList)
import Semantic.Check.Binding.Term (TermBinding (..))
import qualified Semantic.Check.Binding.Term as TermBinding (Type (..))
import Semantic.Check.Context (Context (..))
import qualified Semantic.Index.Table.Term as Term ((!))
import Semantic.Layout (Group)
import Semantic.Stage (Resolve)
import qualified Semantic.Tree.CallHead as Head (CallHead (..))
import qualified Semantic.Tree.Expression as Semantic (Expression (..))
import qualified Semantic.Unify as Unify
import Semantic.Unify.Type (instanced)
import Syntax.Position (Position)

-- |
-- Look at the arguments of a call of a function of a type, for what they
-- tell of its parameters, and at the type the call is wanted at, for what
-- it tells of what the function gives, as in @Just id :: Maybe (forall a.
-- a -> a)@.
quickLook :: Context s scope -> Position -> Unify.Type s scope -> [Semantic.Expression Group Resolve scope] -> Unify.Type s scope -> ST s ()
quickLook context position function arguments wanted = do
  given <- after (length arguments) function
  for_ given $ \given -> looked context position given wanted
  arguments' context position function arguments

arguments' :: Context s scope -> Position -> Unify.Type s scope -> [Semantic.Expression Group Resolve scope] -> ST s ()
arguments' context position function = \case
  [] -> pure ()
  argument : rest ->
    Unify.function function >>= \case
      Nothing -> pure ()
      Just (ForallOver {parameters, constraints = Value {}, result = parameter}, result)
        | null parameters -> do
            found <- peek context argument
            for_ found $ looked context position (instanced mempty parameter)
            arguments' context position result rest
      Just (_, result) -> arguments' context position result rest

-- |
-- The type of an argument, if a look tells it: a variable's type, with its
-- own type variables made new unknowns and nothing asked of them, after
-- what it is given, if it is given anything.
peek :: Context s scope -> Semantic.Expression Group Resolve scope -> ST s (Maybe (Unify.Type s scope))
peek Context {termEnvironment} = \case
  Semantic.CallHead {callHead = Head.Variable {variable, arguments}} -> do
    let TermBinding {typex = binding} = termEnvironment Term.! variable
    ForallOver {parameters, result} <-
      binding >>= \case
        TermBinding.Wobbly scheme -> pure scheme
        TermBinding.Rigid scheme -> pure (Type.Substitute.logical scheme)
    fresh <- traverse Unify.fresh parameters
    after (length (toList arguments)) (instanced fresh result)
  _ -> pure Nothing

-- |
-- What a function gives once it is given some arguments, if its type says.
after :: Int -> Unify.Type s scope -> ST s (Maybe (Unify.Type s scope))
after count typex
  | count <= 0 = pure (Just typex)
  | otherwise =
      Unify.function typex >>= \case
        Just (_, result) -> after (count - 1) result
        Nothing -> pure Nothing

-- |
-- Make a type that is not worked out yet in what a parameter wants into
-- one with a @forall@ that is in the same place in what an argument has.
looked :: Context s scope -> Position -> Unify.Type s scope -> Unify.Type s scope -> ST s ()
looked context position wanted found = do
  wanted <- Unify.settle wanted
  found <- Unify.settle found
  open <- Unify.unknown wanted
  case (wanted, found) of
    (_, Core.Quantified {}) | open -> Unify.unify context position wanted found
    (Core.Call function argument, Core.Call function' argument') -> do
      looked context position function function'
      looked context position argument argument'
    (Core.Function _ parameter result, Core.Function _ parameter' result') -> do
      looked context position parameter parameter'
      looked context position result result'
    -- A function whose parameter has a scheme of its own is a function
    -- whose parameter is a type with that forall.
    (Core.Function _ parameter result, Core.SchemeFunction _ scheme result') -> do
      parameterOpen <- Unify.unknown parameter
      case scheme of
        ForallOver {parameters, constraints = Value {}}
          | null parameters -> pure ()
        _ | parameterOpen -> Unify.unify context position parameter (Core.Quantified scheme)
        _ -> pure ()
      looked context position result result'
    (Core.SchemeFunction _ _ result, Core.SchemeFunction _ _ result') ->
      looked context position result result'
    _ -> pure ()
