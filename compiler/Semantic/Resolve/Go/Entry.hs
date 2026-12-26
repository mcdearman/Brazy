{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Resolves one entry of a data constructor, a thing it holds: its type,
-- which may have a @forall@ of its own, and whether it is lazy, strict, or
-- of a levity it names.
module Semantic.Resolve.Go.Entry where

import qualified Data.Strict.Maybe as Strict
import Semantic.Resolve.Context (Context)
import qualified Semantic.Resolve.Go.Scheme as Scheme
import qualified Semantic.Resolve.Go.Type as Type
import Semantic.Stage (Resolve)
import Semantic.Tree.Entry (Entry (..))
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Tree.Scheme as Resolved (Scheme (..))
import qualified Semantic.Tree.Type as Resolved (Type (..))
import Semantic.Tree.StrictnessAnnotation (StrictnessAnnotation (..))
import Error (constrainedLevity, lazyUnboxedField, nestedStrictness)
import Syntax.Position (Position)
import qualified Syntax.Tree.Constraints as Constraints (Constraints (..))
import qualified Syntax.Tree.Scheme as Written (Scheme (..))
import qualified Syntax.Tree.Entry as Syntax (Entry (..))

resolve :: Context scope -> Syntax.Entry -> Entry Position Resolve scope
resolve context = \case
  -- @!(!t)@ and @~!s (!t)@ say twice how a field is held.
  Syntax.Strict {startPosition, entry}
    | strictness entry -> nestedStrictness startPosition
  Syntax.Polymorphic {startPosition, entry}
    | strictness entry -> nestedStrictness startPosition
  Syntax.Thunked {startPosition, entry}
    | strictness entry -> nestedStrictness startPosition
  -- What requires something is held as a function of the evidence for it,
  -- which is always a value, so a levity on it would say nothing.
  Syntax.Polymorphic {startPosition, entry}
    | constrained entry -> constrainedLevity startPosition
  -- What is held in a thunk is held lazily. For a newtype that has already
  -- made it a type of its own around what it holds.
  Syntax.Thunked {startPosition, entry} ->
    Entry
      { startPosition,
        entry = Scheme.resolve context entry,
        strict = Lazy,
        multiplicity = Strict.Nothing
      }
  Syntax.Lazy {startPosition, entry} ->
    let resolved = Scheme.resolve context entry
     in Entry
          { startPosition,
            -- A value of an unboxed type is always evaluated, so a field of
            -- one is strict, and says so.
            entry = if unboxed resolved then lazyUnboxedField startPosition else resolved,
            strict = Lazy,
            multiplicity = Strict.Nothing
          }
  Syntax.Strict {startPosition, entry} ->
    Entry
      { startPosition,
        entry = Scheme.resolve context entry,
        strict = Strict,
        multiplicity = Strict.Nothing
      }
  Syntax.Polymorphic {startPosition, levity, entry} ->
    Entry
      { startPosition,
        entry = Scheme.resolve context entry,
        strict =
          Polymorphic
            { levity = Type.resolve context levity
            },
        multiplicity = Strict.Nothing
      }

-- |
-- Whether a scheme requires something, as @forall a. Num a => a@ or
-- @() => t@ do.
constrained :: Written.Scheme position -> Bool
constrained scheme = case Written.constraints scheme of
  Constraints.Constraints {} -> True
  _ -> False

-- |
-- Whether a scheme says how it is held, as @!t@ or @~!s t@ do.
strictness :: Written.Scheme position -> Bool
strictness scheme = case Written.constraints scheme of
  Constraints.Strict -> True
  Constraints.Value {} -> True
  _ -> False

-- |
-- Whether a field is written to be of an unboxed type, @Int#@ or @Double#@.
unboxed :: Resolved.Scheme position Resolve scope -> Bool
unboxed Resolved.Scheme {result} = case result of
  Resolved.Constructor {constructor = Type2.UnboxedInt} -> True
  Resolved.Constructor {constructor = Type2.UnboxedDouble} -> True
  _ -> False
