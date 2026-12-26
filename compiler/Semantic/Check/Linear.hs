{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- Counting the uses of linear names, where the @LinearTypes@ extension is
-- on, as the type checker goes, as in GHC's Linear Haskell but with the
-- arithmetic of multiplicities done by Boolean unification.
--
-- Every function's arrow has a multiplicity, @One@ or @Many@ or one not
-- worked out yet (see "Core.Tree.Type"). A name bound by a function's
-- parameter is bound at the arrow's multiplicity, and so is what a pattern
-- of it names; what a @case@ takes apart, and what its patterns name, is
-- bound at a multiplicity of its own, worked out from its uses; and a local
-- definition is bound at one too. A name bound at a multiplicity that is
-- not plainly @Many@ is counted:
--
-- * Each branch of a @case@, a conditional, guards or a function's clauses
--   uses it as often as every other. 'branches' checks them so.
-- * It is used once in all, unless what it is bound at is @Many@: 'close'
--   says so when its scope ends.
-- * Each use is inside the arguments of some functions, each given at the
--   multiplicity of that function's arrow, and its product, which is @One@
--   only if each is, is at most what it is bound at: a name bound at @One@
--   cannot be given to a function that may use what it is given more than
--   once. 'used' says so of each use, and 'scaled' says what a use is
--   inside. Multiplicities are a Boolean, @One@ false and @Many@ true, so a
--   product is their or, and that one is at most another is that the
--   second is their product: Boolean unification works these out
--   ("Semantic.Unify.Region").
--
-- That a use under a product is at most what a name is bound at, for each
-- use, is what Linear Haskell's sum of the uses being at most it comes to,
-- once the number of uses in each branch is known to be one: the sum of
-- uses in different branches is the greatest of them, which is their
-- product too, and it is at most the bound multiplicity if each is.
--
-- A constructor is linear in its fields, unless a field's declaration says
-- otherwise, and what a pattern names of a field is bound at the product of
-- what the constructor is bound at and the field's multiplicity. A use of a
-- function, a constructor among them, may take its arrows to be of more
-- than they are ('weakened'): what uses its argument once may be given
-- where what may use it more often is wanted.
--
-- Nothing is made of any of this once the program is checked: the code is
-- what it would be without the multiplicities.
module Semantic.Check.Linear
  ( arrowMultiplicity,
    bind,
    close,
    Local,
    local,
    counter,
    defining,
    closeCounted,
    used,
    scaled,
    scaledMany,
    branches,
    weakened,
  )
where

import Control.Monad (foldM, zipWithM_)
import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (traverse_)
import Data.List (transpose)
import qualified Data.Map as Map
import Data.STRef (modifySTRef', newSTRef, readSTRef, writeSTRef)
import Data.Traversable (for)
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import qualified Data.Vector.Strict as Vector.Strict
import Error (linearBranches, linearPattern, linearUnder, linearUnused, linearUsedMore)
import Semantic.Check.Binding.Linear (Counted (..), Linearity (..), Use (..))
import Semantic.Check.Context (Context (..))
import Semantic.Check.Temporary.Pattern (Bindings (..), Field (..), Pattern (..), counters)
import qualified Semantic.Index.Link.Term as Term.Link
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope
import Semantic.Tree.Declaration (Declaration (..), Key (..))
import Semantic.Tree.Definition4 (Definition4 (..))
import qualified Semantic.Unify as Unify
import Semantic.Unify.Region (atMost, times)
import Syntax.Position (Position)
import qualified Syntax.Variable as Variable

-- |
-- The multiplicity of a function's arrow where nothing says what it is: one
-- to be worked out, where names are counted, and @Many@ where they are not.
arrowMultiplicity :: Context s scope -> ST s (Unify.Type s scope)
arrowMultiplicity Context {linearity = Linearity {counting}}
  | counting = Unify.fresh Core.multiplicity
  | otherwise = pure Core.many

-- |
-- Check what is inside an argument given at a multiplicity.
scaled :: Unify.Type s scope -> Context s scope -> Context s scope
scaled multiplicity context@Context {linearity = linearity@Linearity {counting, scaling}}
  | counting = context {linearity = linearity {scaling = multiplicity : scaling}}
  | otherwise = context

-- |
-- Check what may be used more than once: a guard, a @do@ block, a
-- comprehension, what a lazy pattern binding takes apart.
scaledMany :: Context s scope -> Context s scope
scaledMany = scaled Core.many

-- |
-- Count a use of a name.
used :: Context s scope -> Position -> Counted s scope -> ST s ()
used context@Context {linearity = Linearity {scaling}} position Counted {multiplicity, depth, use, name, defined} = do
  modifySTRef' use more
  case take (length scaling - depth) scaling of
    [] -> pure ()
    factor : factors -> do
      product <- foldM times factor factors
      atMost context position (linearUnder position defined (Variable.printLiteral' name)) product multiplicity
  where
    more = \case
      Use count -> Use (count + 1)
      Uneven -> Uneven

-- |
-- Count the names a pattern binds at a multiplicity. A name is counted if
-- what it is bound at is not plainly @Many@, and then the pattern has to
-- keep all of what it takes apart: what @_@ leaves, or a record pattern
-- leaves out, is not used; what a lazy pattern takes apart, or what is
-- named twice with @\@@, may be used more than once. Each of those makes
-- the multiplicity @Many@.
bind :: Context s scope -> Unify.Type s scope -> Pattern s scope -> ST s (Pattern s scope)
bind context@Context {linearity = Linearity {counting, scaling}} multiplicity patternx
  | not counting = pure patternx
  | otherwise =
      Unify.identical multiplicity Core.many >>= \case
        True -> pure patternx
        False -> bindAt multiplicity patternx
  where
    depth = length scaling
    -- What a constructor holds is bound at the product of what the
    -- constructor is bound at and the multiplicity of its field: a field
    -- that is not linear is bound at @Many@ whatever the constructor is.
    held multiplicity field patternx =
      Unify.settle field >>= \case
        Core.Constructor Type2.MultiplicityOne -> bindAt multiplicity patternx
        Core.Constructor Type2.MultiplicityMany -> pure patternx
        field -> do
          product <- times multiplicity field
          bindAt product patternx
    bindAt multiplicity = go
      where
        whole position = atMost context position (linearPattern position) Core.many multiplicity
        counter name position = do
          use <- newSTRef (Use 0)
          pure (Just Counted {multiplicity, depth, use, name, position, defined = False})
        go = \case
          patternx@Wildcard {startPosition, names} -> case Map.toList names of
            [] -> patternx <$ whole startPosition
            [(name, position)] -> do
              counted <- counter name position
              pure patternx {counted}
            _ -> patternx <$ whole startPosition
          patternx@Polymorphic {position = startPosition, names} -> case Map.toList names of
            [] -> patternx <$ whole startPosition
            [(name, position)] -> do
              counted <- counter name position
              pure patternx {counted}
            _ -> patternx <$ whole startPosition
          patternx@Opened {inner} -> do
            inner <- go inner
            pure patternx {inner}
          patternx@Match {startPosition, names, irrefutable, match} -> do
            if not (Map.null names) || irrefutable
              then whole startPosition
              else pure ()
            match <- case match of
              match@Constructor {patterns, multiplicities} -> do
                patterns <- sequence (Vector.Strict.zipWith (held multiplicity) multiplicities patterns)
                pure match {patterns}
              match@Record {fields, arity, multiplicities} -> do
                if length fields < arity
                  then whole startPosition
                  else pure ()
                fields <- for fields $ \field@Field {index, field = inner} -> do
                  inner <- held multiplicity (multiplicities Vector.Strict.! index) inner
                  pure field {field = inner}
                pure match {fields}
              match@List {items} -> do
                items <- traverse go items
                pure match {items}
              match -> pure match
            pure patternx {match}

-- |
-- How a local definition is bound: not counted, where names are not; at
-- @Many@, where it is defined together with others, which are checked as
-- one, or is the right-hand side that a pattern binding's names share,
-- which nothing uses but them; or at a multiplicity of its own, worked
-- out from its uses, and counted.
data Local s scope
  = Uncounted
  | Plain
  | Bound !(Counted s scope)

-- |
-- How each of some local definitions is bound.
local :: Context s scope -> Vector (Declaration solve logical locality loeb layout stage scope') -> ST s (Vector (Local s scope))
local Context {linearity = Linearity {counting, scaling}} terms
  | not counting = pure (Uncounted <$ terms)
  | otherwise = for (Vector.indexed terms) $ \(index, Declaration {position, name, definition}) -> case (name, definition) of
      (Unnamed _, _) -> pure Plain
      (_, Link {}) -> pure Plain
      (Named name, _)
        | index `elem` leaders -> pure Plain
        | otherwise -> do
            multiplicity <- Unify.fresh Core.multiplicity
            use <- newSTRef (Use 0)
            pure (Bound Counted {multiplicity, depth = length scaling, use, name, position, defined = True})
  where
    leaders = [leader | Declaration {definition = Link (Term.Link.Declaration leader) _} <- Vector.toList terms]

-- |
-- How the uses of a local definition are counted, if they are.
counter :: Local s scope -> Maybe (Counted s scope)
counter = \case
  Bound counted -> Just counted
  _ -> Nothing

-- |
-- The context a local definition is checked in: inside the multiplicity it
-- is bound at.
defining :: Local s scope -> Context s (Scope.Declaration ':+ scope) -> Context s (Scope.Declaration ':+ scope)
defining = \case
  Uncounted -> id
  Plain -> scaledMany
  Bound Counted {multiplicity} -> scaled (Type.Substitute.shift multiplicity)

-- |
-- Where the scope of a counted name ends: it has to have been used once,
-- or be bound at @Many@.
closeCounted :: Context s scope -> Counted s scope -> ST s ()
closeCounted context Counted {multiplicity, use, name, position, defined} =
  readSTRef use >>= \case
    Use 1 -> pure ()
    Use 0 -> many (linearUnused position defined printed)
    Uneven -> many (linearBranches position defined printed)
    Use _ -> many (linearUsedMore position defined printed)
  where
    printed = Variable.printLiteral' name
    many failure = atMost context position failure Core.many multiplicity

-- |
-- Where the scope of what a pattern names ends: each name it counts has to
-- have been used once, or be bound at @Many@.
close :: Context s scope -> Pattern s scope -> ST s ()
close context patternx = traverse_ (closeCounted context) (counters patternx)

-- |
-- Check branches, only one of which is taken: each has to use each name
-- that is counted as often as every other. What they use is then used as
-- often as one of them uses it.
branches :: Context s scope -> [ST s a] -> ST s [a]
branches Context {linearity = Linearity {counting, active}} actions
  | not counting || null active = sequence actions
  | otherwise = do
      before <- traverse readSTRef active
      checked <- for actions $ \action -> do
        zipWithM_ writeSTRef active before
        result <- action
        after <- traverse readSTRef active
        pure (result, after)
      case checked of
        [] -> pure []
        _ -> do
          zipWithM_ writeSTRef active (map joined (transpose (map snd checked)))
          pure (map fst checked)
  where
    joined = \case
      first : rest
        | all (== first) rest -> first
      _ -> Uneven

-- |
-- A function's type as a use of it may take it: a function that uses its
-- argument once may be given one that may be used more than once, so the
-- multiplicity of each arrow of what it is, after any number of arguments,
-- is made one that is at least that. Where names are counted it is a new
-- one, the product of the two, or the new one alone where the arrow's is
-- @One@; elsewhere nothing is counted and it is @Many@. An arrow that is
-- @Many@ is kept as it is, and so is one that is still to be worked out,
-- in part or whole, as it is in a function's type each time it is taken
-- at new types: it may be worked out to be more as it is.
weakened :: Context s scope -> Unify.Type s scope -> ST s (Unify.Type s scope)
weakened context@Context {linearity = Linearity {counting}} typex =
  Unify.settle typex >>= \case
    Core.Function multiplicity parameter result -> do
      multiplicity <- weaker multiplicity
      result <- weakened context result
      pure (Core.Function multiplicity parameter result)
    Core.SchemeFunction multiplicity scheme result -> do
      multiplicity <- weaker multiplicity
      result <- weakened context result
      pure (Core.SchemeFunction multiplicity scheme result)
    settled -> pure settled
  where
    weaker multiplicity =
      Unify.settle multiplicity >>= \case
        Core.Constructor Type2.MultiplicityMany -> pure Core.many
        Core.Constructor Type2.MultiplicityOne
          | counting -> Unify.fresh Core.multiplicity
          | otherwise -> pure Core.many
        settled
          | counting -> do
              -- One that is still to be worked out may be worked out to
              -- be more as it is.
              open <- unknowns settled
              if open
                then pure settled
                else do
                  more <- Unify.fresh Core.multiplicity
                  times settled more
          | otherwise -> pure Core.many
    unknowns typex =
      Unify.settle typex >>= \case
        Core.Logical _ -> Unify.unknown typex
        Core.Call function argument -> (||) <$> unknowns function <*> unknowns argument
        _ -> pure False
