{-# LANGUAGE_HAZY UnorderedRecords #-}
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
--
-- Multiplicities are worked out the same way. A multiplicity is of the kind
-- @Multiplicity@, which has only @One@ and @Many@ in it, so it is a Boolean:
-- @One@ is false and @Many@ true, @MultMul m n@ (their product, which is
-- @One@ only if both are) is or, @MultMin@ is and, @MultXor@ exclusive or
-- and @MultNot@ not. A multiplicity made with one of these is made the
-- same as another by Boolean unification. @One@ and @Many@ alone are made
-- the same as anything as types are, so that the plain arrows of a program
-- are made the same as quickly as ever. That a multiplicity is at most
-- another, as what a linear name is used under has to be at most what it
-- is bound at (see "Semantic.Check.Linear"), is that the second is the same
-- as the product of the two: 'atMost'.
module Semantic.Unify.Region
  ( regional,
    unifyRegion,
    atMost,
    times,
    Simplified (..),
    Outer (..),
    simplified,
    equivalent,
    lower,
  )
where

import Control.Monad.ST (ST)
import Core.Tree.Type (TypeF (..))
import Data.Map (Map)
import qualified Data.Map as Map
import Control.Applicative ((<|>))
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
-- The two Boolean algebras of types: regions and multiplicities.
data Algebra = Regions | Multiplicities

-- | The type constructors of an algebra: false, true, or, and, exclusive or
-- and not.
data Operators scope = Operators
  { false :: !(Type2.Index scope),
    true :: !(Type2.Index scope),
    joining :: !(Type2.Index scope),
    meeting :: !(Type2.Index scope),
    exclusive :: !(Type2.Index scope),
    negating :: !(Type2.Index scope)
  }

operators :: Algebra -> Operators scope
operators = \case
  Regions ->
    Operators
      { false = Type2.RegionNone,
        true = Type2.RegionAll,
        joining = Type2.RegionJoin,
        meeting = Type2.RegionMeet,
        exclusive = Type2.RegionXor,
        negating = Type2.RegionNot
      }
  Multiplicities ->
    Operators
      { false = Type2.MultiplicityOne,
        true = Type2.MultiplicityMany,
        joining = Type2.MultiplicityJoin,
        meeting = Type2.MultiplicityMeet,
        exclusive = Type2.MultiplicityXor,
        negating = Type2.MultiplicityNot
      }

-- |
-- The algebra of a type, as far as it is worked out, if it is made with
-- one of its operators. The empty region and the whole one are regions
-- made so too; @One@ and @Many@ alone are not.
algebra :: Type s scope -> ST s (Maybe Algebra)
algebra = \case
  Logical logical ->
    solution logical >>= \case
      Just typex -> algebra typex
      Nothing -> pure Nothing
  Call (Call (Constructor operator) _) _
    | elem operator [Type2.RegionJoin, Type2.RegionMeet, Type2.RegionXor] -> pure (Just Regions)
    | elem operator [Type2.MultiplicityJoin, Type2.MultiplicityMeet, Type2.MultiplicityXor] -> pure (Just Multiplicities)
  Call (Constructor Type2.RegionNot) _ -> pure (Just Regions)
  Call (Constructor Type2.MultiplicityNot) _ -> pure (Just Multiplicities)
  Constructor Type2.RegionNone -> pure (Just Regions)
  Constructor Type2.RegionAll -> pure (Just Regions)
  _ -> pure Nothing

-- |
-- Whether a type, as far as it is worked out, is a region made with one of
-- the operators of regions or with @Not@, or is the empty region or the
-- whole one, or a multiplicity made with one of the operators of
-- multiplicities. Two such are made the same here and not as types are.
regional :: Type s scope -> ST s Bool
regional typex = maybe False (const True) <$> algebra typex

-- |
-- Make two regions, or two multiplicities, the same. The first is the
-- expected one and the second the actual one, as for
-- 'Semantic.Unify.Type.unify'.
unifyRegion :: Context s scope -> Position -> Type s scope -> Type s scope -> ST s ()
unifyRegion context position left right =
  booleanly context position (abort position (Unify context left right)) [left, right]

-- |
-- Make a multiplicity at most another: what is used where the first says
-- may be used where the second says. That is that the second is the same as
-- the product of the two, @MultMul first second@, which is so if the first
-- is @One@ or the second is @Many@. If it cannot be, the action given fails.
atMost :: forall s scope. Context s scope -> Position -> ST s () -> Type s scope -> Type s scope -> ST s ()
atMost context position failure lesser greater = do
  low <- constant lesser
  high <- constant greater
  case (low, high) of
    -- Most are plainly so, and need no working out.
    (Just Type2.MultiplicityOne, _) -> pure ()
    (_, Just Type2.MultiplicityMany) -> pure ()
    _ -> outward greater >>= \case
      -- One not worked out yet of a scope further out is worked out there,
      -- if the lesser one can be said there.
      Just made -> made
      Nothing ->
        open greater >>= \case
          -- A multiplicity not worked out yet is at least another if it is
          -- the product of that one and any: that is the most general
          -- answer, and the plainest to read.
          Just reference -> do
            mentioned <- mentions reference lesser
            if mentioned
              then plainly
              else
                readSTRef reference >>= \case
                  Unsolved {erasure} -> do
                    slack <- fresh Multiplicity
                    answer <- times lesser slack
                    occurs context position erasure reference answer
                    writeSTRef reference $! Solved answer
                  _ -> plainly
          Nothing -> plainly
  where
    outward :: Type s scope -> ST s (Maybe (ST s ()))
    outward = \case
      Logical logical ->
        solution logical >>= \case
          Just typex -> outward typex
          Nothing -> case logical of
            Shift logical' -> do
              lowered <- lower lesser
              pure $ case lowered of
                Just lesser' -> Just (atMost (Shift0.unshift context) position failure lesser' (Logical logical'))
                Nothing -> Nothing
            Box _ -> pure Nothing
      _ -> pure Nothing
    -- Otherwise it is worked out by Boolean unification. What is in the
    -- greater one is numbered last, so that it is what is worked out first.
    plainly = booleanly context position failure [Constructor Type2.MultiplicityJoin `Call` lesser `Call` greater, greater]
    open :: Type s scope -> ST s (Maybe (STRef s (Box s scope)))
    open = \case
      Logical logical@(Box reference) ->
        solution logical >>= \case
          Just typex -> open typex
          Nothing ->
            readSTRef reference >>= \case
              Unsolved {} -> pure (Just reference)
              _ -> pure Nothing
      _ -> pure Nothing
    mentions :: STRef s (Box s scope) -> Type s scope -> ST s Bool
    mentions reference = \case
      Logical logical@(Box reference')
        | reference == reference' -> pure True
        | otherwise ->
            solution logical >>= \case
              Just typex -> mentions reference typex
              Nothing -> pure False
      Logical (Shift _) -> pure False
      Call function argument -> (||) <$> mentions reference function <*> mentions reference argument
      _ -> pure False
    constant :: Type s scope -> ST s (Maybe (Type2.Index scope))
    constant = \case
      Logical logical ->
        solution logical >>= \case
          Just typex -> constant typex
          Nothing -> pure Nothing
      Constructor index -> pure (Just index)
      _ -> pure Nothing

-- |
-- A region, or a multiplicity, written as plainly as it can be: as the shape
-- of its polynomial, so that two that are the same whatever their atoms are
-- written alike as far as their atoms are numbered alike. @Not Everywhere@
-- is @Nowhere@, @s \/ Not s@ is @Everywhere@ and @s /\ s@ is @s@.
data Simplified s scope = Simplified
  { simplest :: !(Type s scope),
    -- | Whether it is neither a constant nor a single atom: what it is
    -- depends on more than one atom, or on one that it says is not.
    compound :: !Bool,
    -- | The unknowns of this scope that are in it, as atoms or inside
    -- them, as @a@ is in @Maybe a@.
    unworked :: [STRef s (Box s scope)],
    -- | An unknown of a scope further out that is in it, if one is.
    beyond :: !(Maybe (Outer s scope))
  }

simplified :: Type s scope -> ST s (Simplified s scope)
simplified typex = do
  found <- algebra typex
  let kind = case found of
        Just Multiplicities -> Multiplicities
        _ -> Regions
  table <- newSTRef Map.empty
  made <- polynomial (operators kind) table typex
  simplest <- term (operators kind) table made
  atoms <- readSTRef table
  let used = [atom | (index, atom) <- Map.toList atoms, Set.member index (Boolean.atoms made)]
  beyond <- firstJust (further <$> used)
  inside <- concat <$> traverse nested [typex' | Atom typex' <- used]
  pure
    Simplified
      { simplest,
        compound = case Boolean.shape made of
          Boolean.Zero -> False
          Boolean.One -> False
          Boolean.Atom _ -> False
          _ -> True,
        unworked = [reference | Unknown reference <- used] ++ inside,
        beyond
      }
  where
    further :: Atom s scope -> ST s (Maybe (Outer s scope))
    further = \case
      Atom (Logical (Shift logical)) ->
        solution logical >>= \case
          Just _ -> pure Nothing
          Nothing -> pure (Just (Outer logical))
      _ -> pure Nothing
    firstJust :: [ST s (Maybe a)] -> ST s (Maybe a)
    firstJust = \case
      [] -> pure Nothing
      first : rest ->
        first >>= \case
          Just found -> pure (Just found)
          Nothing -> firstJust rest
    nested :: Type s scope -> ST s [STRef s (Box s scope)]
    nested = \case
      Logical logical@(Box reference) ->
        solution logical >>= \case
          Just known -> nested known
          Nothing ->
            readSTRef reference >>= \case
              Unsolved {} -> pure [reference]
              _ -> pure []
      Call function argument -> (++) <$> nested function <*> nested argument
      Function multiplicity argument result -> concat <$> traverse nested [multiplicity, argument, result]
      _ -> pure []

-- |
-- Whether two regions, or two multiplicities, are already the same whatever
-- their atoms are, with nothing made to be anything: their exclusive or is
-- empty.
equivalent :: Type s scope -> Type s scope -> ST s Bool
equivalent left right = do
  found <- (<|>) <$> algebra left <*> algebra right
  let kind = case found of
        Just Multiplicities -> Multiplicities
        _ -> Regions
  table <- newSTRef Map.empty
  left <- polynomial (operators kind) table left
  right <- polynomial (operators kind) table right
  pure (Boolean.isZero (left + right))

-- |
-- Make the exclusive or of some Boolean types zero, or fail with the action
-- given.
booleanly :: Context s scope -> Position -> ST s () -> [Type s scope] -> ST s ()
booleanly context position failure terms = do
  found <- traverse algebra terms
  let kind = case [found | Just found <- found] of
        Multiplicities : _ -> Multiplicities
        _ -> Regions
  -- If they cannot be made the same, the unknowns that were worked out on
  -- the way are put back as they were, so that the two are shown as they
  -- were given.
  written <- newSTRef (pure ())
  let mismatch = do
        undo <- readSTRef written
        undo
        failure
  empty (operators kind) context position written mismatch terms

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
empty :: forall s scope. (forall scope'. Operators scope') -> Context s scope -> Position -> STRef s (ST s ()) -> ST s () -> [Type s scope] -> ST s ()
empty algebra context position written mismatch regions = do
  table <- newSTRef Map.empty
  problem <- sum <$> traverse (polynomial algebra table) regions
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
          region <- term algebra table eliminated
          region <- unshift context position region
          empty algebra (Shift0.unshift context) position written mismatch [region]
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
      region <- term algebra table polynomial
      case Map.lookup index atoms of
        Just (Unknown reference) ->
          readSTRef reference >>= \case
            box@Unsolved {kind, constraints, erasure} -> do
              occurs context position erasure reference region
              typeCheck context position kind region
              reconstrain context position reference constraints region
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
polynomial :: forall s scope. Operators scope -> STRef s (Map Int (Atom s scope)) -> Type s scope -> ST s Polynomial
polynomial Operators {false, true, joining, meeting, exclusive, negating} table = go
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
      Call (Call (Constructor operator) left) right
        | operator == joining -> Boolean.disjunction <$> go left <*> go right
        | operator == meeting -> (*) <$> go left <*> go right
        | operator == exclusive -> (+) <$> go left <*> go right
      Call (Constructor operator) inner
        | operator == negating -> (+ 1) <$> go inner
      Constructor constant
        | constant == false -> pure 0
        | constant == true -> pure 1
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
term :: Operators scope -> STRef s (Map Int (Atom s scope)) -> Polynomial -> ST s (Type s scope)
term Operators {false, true, joining, meeting, exclusive, negating} table polynomial = do
  atoms <- readSTRef table
  let atom index = case Map.lookup index atoms of
        Just (Unknown reference) -> Logical (Box reference)
        Just (Atom typex) -> typex
        Nothing -> error "an atom that is not numbered"
      operator index left right = Constructor index `Call` left `Call` right
      written = \case
        Boolean.Zero -> Constructor false
        Boolean.One -> Constructor true
        Boolean.Atom index -> atom index
        Boolean.Not inner -> Constructor negating `Call` written inner
        Boolean.Join left right -> operator joining (written left) (written right)
        Boolean.Meet left right -> operator meeting (written left) (written right)
        Boolean.Xor left right -> operator exclusive (written left) (written right)
  pure (written (Boolean.shape polynomial))

-- |
-- A multiplicity said in the scope further out, if it can be: if what is
-- not worked out in it is of a scope further out, and its type variables
-- are too.
lower :: Type s (scope' ':+ scopes) -> ST s (Maybe (Type s scopes))
lower = \case
  Logical (Shift logical) -> pure (Just (Logical logical))
  Logical logical@(Box _) ->
    solution logical >>= \case
      Just typex -> lower typex
      Nothing -> pure Nothing
  Constructor index -> pure (Constructor <$> Type2.partialUnshift Nothing index)
  Variable index -> pure (Variable <$> Local.partialUnshift Nothing index)
  Call function argument -> do
    function <- lower function
    argument <- lower argument
    pure (Call <$> function <*> argument)
  _ -> pure Nothing

-- |
-- The product of two multiplicities, @MultMul@, written as plainly as it
-- can be where either is known: @One@ times any is that one, and @Many@
-- times any is @Many@.
times :: Type s scope -> Type s scope -> ST s (Type s scope)
times left right = do
  left' <- known left
  right' <- known right
  pure $ case (left', right') of
    (Constructor Type2.MultiplicityOne, _) -> right
    (_, Constructor Type2.MultiplicityOne) -> left
    (Constructor Type2.MultiplicityMany, _) -> Constructor Type2.MultiplicityMany
    (_, Constructor Type2.MultiplicityMany) -> Constructor Type2.MultiplicityMany
    _ -> Constructor Type2.MultiplicityJoin `Call` left `Call` right
  where
    known :: Type s scope -> ST s (Type s scope)
    known = \case
      Logical logical ->
        solution logical >>= \case
          Just typex -> known typex
          Nothing -> pure (Logical logical)
      typex -> pure typex
