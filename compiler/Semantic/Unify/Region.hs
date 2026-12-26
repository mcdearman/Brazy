-- |
-- Making regions the same, by Boolean unification. A region is a set of
-- places that state is kept in: the @s@ of an @ST s a@ action is the region
-- it may touch. Regions are made of others with @\\/@ (union), @/\\@
-- (intersection), @<+>@ (exclusive or) and @Not@ (complement), from
-- @Nowhere@ (the empty region) and @Everywhere@ (the whole one), so a region
-- is a Boolean expression: its atoms are the unknowns that the checker has
-- not worked out yet, and the regions that stand for themselves, such as a
-- signature's type variables and @RealWorld@. Two regions are the same if their exclusive or is the empty
-- region whatever the atoms that stand for themselves are, and the unknowns
-- are worked out so that it is, by "Semantic.Unify.Boolean".
--
-- A region is a type of kind @Type@, as the state of an action is in GHC,
-- so that code written for GHC's @ST@ means here what it does there. Only
-- regions written with the operators are worked out this way: any other
-- two types are made the same as ever. Any other type in a region, such as
-- @Maybe a@, is an atom too, and is the same atom as another only if the
-- two are already known to be the same type.
--
-- What an unknown of a scope further out is worked out to be cannot be said
-- in terms of what is of this scope. So the unknowns of this scope are
-- worked out first. What is left to be made empty, if anything, must be
-- empty whatever the regions of this scope that stand for themselves are,
-- which is so if it is empty both where each is empty and where each is
-- everything. That is moved to the scope further out and worked out there.
-- Aith did the same when a type variable went out of scope.
module Semantic.Unify.Region (regional, unifyRegion) where

import Control.Monad.ST (ST)
import Core.Tree.Type (TypeF (..))
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (isJust)
import Data.STRef (STRef, modifySTRef, newSTRef, readSTRef, writeSTRef)
import qualified Data.Set as Set
import Semantic.Check.Context (Context)
import qualified Semantic.Index.Local as Local (partialUnshift)
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..))
import qualified Semantic.Shift0 as Shift0
import Semantic.Unify.Boolean (Polynomial)
import qualified Semantic.Unify.Boolean as Boolean
import {-# SOURCE #-} Semantic.Unify.Error (Error (..), abort)
import Semantic.Unify.Type
  ( Box (..),
    Logical (..),
    Type,
    fresh,
    identical,
    occurs,
    reconstrain,
    same,
    solution,
    typeCheck,
    unshift,
  )
import Syntax.Position (Position)

-- |
-- Whether a type, as far as it is worked out, is a region made with one of
-- the operators of regions or with @Not@, or is the empty region or the
-- whole one. Two such are made the same here and not as types are.
regional :: Type s scope -> ST s Bool
regional = \case
  Logical logical ->
    solution logical >>= \case
      Just typex -> regional typex
      Nothing -> pure False
  Call (Call (Constructor operator) _) _ -> pure (elem operator [Type2.RegionJoin, Type2.RegionMeet, Type2.RegionXor])
  Call (Constructor Type2.RegionNot) _ -> pure True
  Constructor Type2.RegionNone -> pure True
  Constructor Type2.RegionAll -> pure True
  _ -> pure False

-- |
-- Make two regions the same. The first is the expected one and the second
-- the actual one, as for 'Semantic.Unify.Type.unify'.
unifyRegion :: Context s scope -> Position -> Type s scope -> Type s scope -> ST s ()
unifyRegion context position left right = do
  -- If they cannot be made the same, the unknowns that were worked out on
  -- the way are put back as they were, so that the two are shown as they
  -- were given.
  written <- newSTRef (pure ())
  let mismatch = do
        undo <- readSTRef written
        undo
        abort position (Unify context left right)
  empty context position written mismatch [left, right]

-- | An atom of a region: an unknown of this scope, or anything else.
data Atom s scope
  = Unknown !(STRef s (Box s scope))
  | Atom !(Type s scope)

-- | An unknown from a scope further out, which says that there is one.
data Outer s scope where
  Outer :: Logical s scopes -> Outer s (scope ':+ scopes)

-- |
-- Make the exclusive or of some regions the empty region, or fail with
-- the action given.
empty :: forall s scope. Context s scope -> Position -> STRef s (ST s ()) -> ST s () -> [Type s scope] -> ST s ()
empty context position written mismatch regions = do
  table <- newSTRef Map.empty
  problem <- sum <$> traverse (polynomial table) regions
  atoms <- readSTRef table
  let unknowns = [index | (index, Unknown _) <- Map.toList atoms]
  left <- Boolean.solve (renew table) (answer table) unknowns [problem]
  case left of
    [] -> pure ()
    problems -> do
      let problem = Boolean.combine problems
      atoms <- readSTRef table
      outer <- firstJust [outward atom | index <- Set.toList (Boolean.atoms problem), Just atom <- [Map.lookup index atoms]]
      case outer of
        Nothing -> mismatch
        Just (Outer _) -> do
          -- What stands for itself here is eliminated: what is left has to
          -- be empty whatever it is.
          let here index = case Map.lookup index atoms of
                Just (Atom typex) -> not (movable typex)
                _ -> True
              eliminated = foldl (flip Boolean.eliminate) problem (filter here (Set.toList (Boolean.atoms problem)))
          region <- term table eliminated
          region <- unshift context position region
          empty (Shift0.unshift context) position written mismatch [region]
  where
    -- Whether an atom can be said in the scope further out.
    movable :: Type s (scope' ':+ scopes) -> Bool
    movable = \case
      Logical (Shift _) -> True
      Logical (Box _) -> False
      Variable index -> isJust (Local.partialUnshift Nothing index)
      Constructor index -> isJust (Type2.partialUnshift Nothing index)
      _ -> False
    -- An unknown from further out, if an atom is one.
    outward :: Atom s scope -> ST s (Maybe (Outer s scope))
    outward = \case
      Atom (Logical (Shift logical)) -> do
        unknown <- unsolved logical
        pure (if unknown then Just (Outer logical) else Nothing)
      _ -> pure Nothing
    unsolved :: Logical s scope' -> ST s Bool
    unsolved = \case
      Box reference ->
        readSTRef reference >>= \case
          Unsolved {} -> pure True
          _ -> pure False
      Shift logical -> unsolved logical
    -- A new unknown for one that is part of its own answer.
    renew :: STRef s (Map Int (Atom s scope)) -> Int -> ST s Int
    renew table index = do
      atoms <- readSTRef table
      case Map.lookup index atoms of
        Just (Unknown reference) ->
          readSTRef reference >>= \case
            Unsolved {kind} -> do
              made <- fresh kind
              case made of
                Logical (Box reference) -> add table (Unknown reference)
                _ -> error "a new unknown that is not one"
            _ -> error "a region that is worked out is worked out again"
        _ -> error "an answer for what is not an unknown"
    answer :: STRef s (Map Int (Atom s scope)) -> Int -> Polynomial -> ST s ()
    answer table index polynomial = do
      atoms <- readSTRef table
      region <- term table polynomial
      case Map.lookup index atoms of
        Just (Unknown reference) ->
          readSTRef reference >>= \case
            box@Unsolved {kind, constraints, erasure} -> do
              occurs context position erasure reference region
              typeCheck context position kind region
              reconstrain context position constraints region
              writeSTRef reference $! Solved region
              modifySTRef written (writeSTRef reference box >>)
            _ -> error "a region that is worked out is worked out again"
        _ -> error "an answer for what is not an unknown"
    firstJust :: [ST s (Maybe a)] -> ST s (Maybe a)
    firstJust = \case
      [] -> pure Nothing
      first : rest ->
        first >>= \case
          Just found -> pure (Just found)
          Nothing -> firstJust rest

-- |
-- A region as a polynomial, with its atoms numbered in a table.
polynomial :: forall s scope. STRef s (Map Int (Atom s scope)) -> Type s scope -> ST s Polynomial
polynomial table = go
  where
    go :: Type s scope -> ST s Polynomial
    go typex = case typex of
      Logical logical ->
        solution logical >>= \case
          Just known -> go known
          Nothing -> case logical of
            Box reference ->
              readSTRef reference >>= \case
                Unsolved {} -> Boolean.atom <$> index (Unknown reference)
                _ -> Boolean.atom <$> index (Atom typex)
            Shift _ -> Boolean.atom <$> index (Atom typex)
      Call (Call (Constructor Type2.RegionJoin) left) right -> Boolean.disjunction <$> go left <*> go right
      Call (Call (Constructor Type2.RegionMeet) left) right -> (*) <$> go left <*> go right
      Call (Call (Constructor Type2.RegionXor) left) right -> (+) <$> go left <*> go right
      Call (Constructor Type2.RegionNot) inner -> (+ 1) <$> go inner
      Constructor Type2.RegionNone -> pure 0
      Constructor Type2.RegionAll -> pure 1
      _ -> Boolean.atom <$> index (Atom typex)
    index :: Atom s scope -> ST s Int
    index atom = do
      atoms <- readSTRef table
      found <- firstMatch atom (Map.toList atoms)
      case found of
        Just index -> pure index
        Nothing -> add table atom
    firstMatch atom = \case
      [] -> pure Nothing
      (index, atom') : rest -> do
        equal <- same' atom atom'
        if equal then pure (Just index) else firstMatch atom rest
    same' left right = case (left, right) of
      (Unknown reference, Unknown reference') -> pure (reference == reference')
      (Atom (Logical logical), Atom (Logical logical')) -> pure (same logical logical')
      (Atom (Logical _), _) -> pure False
      (_, Atom (Logical _)) -> pure False
      (Atom typex, Atom typex') -> identical typex typex'
      _ -> pure False

-- | Number a new atom.
add :: STRef s (Map Int (Atom s scope)) -> Atom s scope -> ST s Int
add table atom = do
  atoms <- readSTRef table
  let index = Map.size atoms
  modifySTRef table (Map.insert index atom)
  pure index

-- |
-- A polynomial as a region, written as "Semantic.Unify.Boolean.shape" says.
term :: STRef s (Map Int (Atom s scope)) -> Polynomial -> ST s (Type s scope)
term table polynomial = do
  atoms <- readSTRef table
  let atom index = case Map.lookup index atoms of
        Just (Unknown reference) -> Logical (Box reference)
        Just (Atom typex) -> typex
        Nothing -> error "an atom that is not numbered"
      operator index left right = Constructor index `Call` left `Call` right
      written = \case
        Boolean.Zero -> Constructor Type2.RegionNone
        Boolean.One -> Constructor Type2.RegionAll
        Boolean.Atom index -> atom index
        Boolean.Not inner -> Constructor Type2.RegionNot `Call` written inner
        Boolean.Join left right -> operator Type2.RegionJoin (written left) (written right)
        Boolean.Meet left right -> operator Type2.RegionMeet (written left) (written right)
        Boolean.Xor left right -> operator Type2.RegionXor (written left) (written right)
  pure (written (Boolean.shape polynomial))
