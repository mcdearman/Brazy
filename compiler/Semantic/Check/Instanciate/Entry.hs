{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- One thing a constructor holds, made fresh for checking: its type in terms
-- of the types the data type was given, and its levity. A type with a
-- @forall@ of its own is kept as it is, and is taken at types yet to be
-- found where what is held is taken out.
module Semantic.Check.Instanciate.Entry where

import Control.Monad.ST (ST)
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.Entry (Entry, EntryF (..))
import qualified Core.Tree.Entry as Entry (levity)
import Core.Tree.Forall (ForallOver (..))
import Core.Tree.Instanciation (StrategyF (..))
import qualified Core.Tree.Instanciation as Instanciation (strategy)
import qualified Core.Tree.Forall as Forall (mono)
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Vector.Strict as Strict
import qualified Data.Vector.Strict as Strict.Vector (empty)
import qualified Core.Substitute as Substitute
import Core.Representation (Representation (Boxed))
import qualified Core.Representation as Representation (strictly)
import Core.Tree.Type ((#), (-#>))
import qualified Core.Tree.Type as Type (constructor, strict)
import qualified Semantic.Index.Type2 as Type2
import Error (unsupportedFeaturePolymorphicComponents)
import {-# SOURCE #-} Semantic.Check.Context (Context)
import qualified Semantic.Check.Mask as Mask
import Semantic.Scope (Environment (..), Local, Singleton (..))
import qualified Semantic.Shift as Shift
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

data EntryInstance s scope = EntryInstance
  { position :: !Position,
    -- | The type of what is held, when that is a type. When it has a
    -- @forall@ of its own this is not to be asked for: whatever asks takes
    -- what is held for something of one type, and that is not done.
    entry :: Unify.Type s scope,
    -- | The type of what is held, as a type that may have a @forall@.
    scheme :: !(Unify.Forall s scope),
    -- | Whether it has one.
    quantified :: !Bool,
    levity :: !(Unify.Type s scope),
    -- | How it is kept. A constructor says so of everything it holds. What a
    -- function is given is only said to be boxed here, and is asked of its
    -- type where that matters.
    representation :: !Representation
  }

-- |
-- The type of a function that is given what a constructor holds. What is
-- not boxed is always evaluated, so it is given that way.
arrowTo :: EntryInstance s scope -> Unify.Type s scope -> Unify.Type s scope
arrowTo EntryInstance {entry, representation} result = case representation of
  Boxed -> entry -#> result
  _ -> Type.constructor Type2.StrictArrow # entry # result

-- |
-- The levity of what a constructor holds, as Core is told it: for what is
-- not boxed, it says how it is kept.
kept :: EntryInstance s scope -> Unify.Type s scope
kept EntryInstance {levity, representation} = case representation of
  Boxed -> levity
  _ -> Representation.strictly representation

instanciate :: Position -> Strict.Vector (Unify.Type s scope) -> Entry (Local ':+ scope) -> EntryInstance s scope
instanciate position fresh held@Entry {entry = scheme@ForallOver {parameters, constraints, result}, representation}
  | null parameters,
    Value {} <- constraints,
    entry <- Type.Substitute.substitute types (Shift.map (Shift.Unshift $ error "a type variable that nothing binds") result) =
      EntryInstance
        { position,
          entry,
          scheme = Forall.mono (Type.Substitute.substitute types levity) entry,
          quantified = False,
          levity = Type.Substitute.substitute types levity,
          representation
        }
  | otherwise =
      EntryInstance
        { position,
          entry = unsupportedFeaturePolymorphicComponents position,
          scheme = Type.Substitute.substitute types scheme,
          quantified = True,
          -- What requires something is a function of the evidence for it.
          -- That function is what is held, and not something that is yet to
          -- be worked out to be it, so that it can be given the evidence
          -- wherever it is taken out.
          levity = Type.Substitute.substitute types levity,
          representation
        }
  where
    types = fresh
    levity = Entry.levity held

-- |
-- What a function is given, as the scheme of its parameter says: it is
-- checked, and bound by the function, as what a constructor holds is. A
-- scheme with no variables of its own that requires nothing is a type at a
-- levity.
given :: Position -> Unify.Forall s scope -> EntryInstance s scope
given position scheme@ForallOver {parameters, constraints, result} = case constraints of
  Value {levity}
    | null parameters ->
        EntryInstance
          { position,
            entry = Type.Substitute.map unbound result,
            scheme,
            quantified = False,
            levity,
            representation = Boxed
          }
    | otherwise ->
        EntryInstance
          { position,
            entry = unsupportedFeaturePolymorphicComponents position,
            scheme,
            quantified = True,
            levity,
            representation = Boxed
          }
  -- What requires something is given as a function of the evidence for it,
  -- which is a value.
  Constraints {} ->
    EntryInstance
      { position,
        entry = unsupportedFeaturePolymorphicComponents position,
        scheme,
        quantified = True,
        levity = Type.strict,
        representation = Boxed
      }
  where
    unbound =
      Type.Substitute.Category
        { mapType = id,
          category = Substitute.SubstituteLocal Shift.Id (Substitute.Types Strict.Vector.empty) Singleton
        }

-- |
-- The type of what is held, where it is taken out with nothing said of what
-- type it is taken at: a type with a @forall@ is taken at types that are
-- yet to be found. One that requires something cannot be taken out this
-- way, because there is nowhere here to say what evidence it is given.
taken :: Context s scope -> Position -> EntryInstance s scope -> ST s (Unify.Type s scope)
taken context position EntryInstance {entry, scheme, quantified}
  | not quantified = pure entry
  | otherwise = do
      (typex, instanciation) <- Unify.instanciate context position scheme
      case Instanciation.strategy instanciation of
        Mono {} -> pure typex
        Instanciation {} -> unsupportedFeaturePolymorphicComponents position

-- |
-- The type of what is held, where it is taken out, and, if its scheme
-- requires something, how it is taken: at which types and with what
-- evidence, which whatever takes it out applies.
takenWith :: Context s scope -> Position -> EntryInstance s scope -> ST s (Unify.Type s scope, Maybe (Unify.Instanciation s scope))
takenWith context position EntryInstance {entry, scheme, quantified}
  | not quantified = pure (entry, Nothing)
  | otherwise = do
      (typex, instanciation) <- Unify.instanciate context position scheme
      pure $ case Instanciation.strategy instanciation of
        Mono {} -> (typex, Nothing)
        Instanciation {} -> (typex, Just instanciation)

mark :: Context s scope -> EntryInstance s scope -> ST s ()
mark context EntryInstance {position, levity} =
  Unify.mark context position Mask.Known levity
