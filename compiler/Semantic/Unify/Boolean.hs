-- |
-- Boolean unification: making two Boolean expressions the same by working
-- out what their unknowns are.
--
-- This is a port of Freddy's (Superstar64) reference implementation,
-- @Unify.hs@ of https://github.com/Superstar64/Boolean_Unification at commit
-- 23366bfd9c03d477bca7b60f452cdc494dd21155 (Boost Software License 1.0,
-- Copyright 2023 Freddy A Cubas), which Aith used as @Misc.Boolean@. It
-- follows "Embedding Boolean Expressions into Logic Programming" (Büttner
-- and Simonis). As he planned for Hazy, it is stricter and keeps its state
-- in 'ST': the polynomials are strict sets of strict sets of atoms that are
-- numbers, the sums and products are strict folds, and an answer is written
-- into its unknown as soon as it is found, through the function it is
-- given, instead of being gathered into a substitution. So there is no
-- substituting back: an answer that names an unknown found later reads
-- that unknown's box when it is looked at. And where an unknown is part of
-- its own answer, a new unknown is made for it there, which is what his
-- @renameAnswers@ did with names.
module Semantic.Unify.Boolean
  ( Polynomial,
    Shape (..),
    shape,
    atom,
    disjunction,
    isZero,
    atoms,
    eliminate,
    combine,
    solve,
  )
where

import Data.List (sortOn)
import Data.Set (Set)
import qualified Data.Set as Set

-- |
-- A polynomial of the Boolean ring: a sum, which is exclusive or, of
-- products, which are and, of atoms. An empty product is one, which is
-- true, and an empty sum is zero, which is false. What an atom is the one
-- who makes the polynomial says: here it is a number, an index into a table
-- of unknowns and of types that stand for themselves.
newtype Polynomial = Polynomial (Set (Set Int))

instance Eq Polynomial where
  Polynomial left == Polynomial right = left == right

instance Show Polynomial where
  showsPrec d (Polynomial terms) = showParen (d > 10) $ showString "Polynomial " . showsPrec 11 terms

instance Num Polynomial where
  -- 0 is false, 1 is true
  fromInteger n
    | even n = Polynomial Set.empty
    | otherwise = Polynomial (Set.singleton Set.empty)

  -- logical and
  Polynomial left * Polynomial right =
    foldl'
      (+)
      0
      [Polynomial (Set.singleton (Set.union term term')) | term <- Set.toList left, term' <- Set.toList right]

  -- logical xor
  Polynomial left + Polynomial right = Polynomial (Set.union (Set.difference left right) (Set.difference right left))
  abs = id
  negate = id
  signum _ = 1

atom :: Int -> Polynomial
atom index = Polynomial (Set.singleton (Set.singleton index))

-- |
-- Logical or.
disjunction :: Polynomial -> Polynomial -> Polynomial
disjunction left right = left + right + left * right

isZero :: Polynomial -> Bool
isZero (Polynomial terms) = Set.null terms

atoms :: Polynomial -> Set Int
atoms (Polynomial terms) = Set.unions (Set.toList terms)

-- |
-- A polynomial written with or, and and not where it can be, which is how it
-- is shown: an answer such as @x + y + x * y@ is @x \\/ y@, and @x + 1@ is
-- @Not x@. Where an atom being true makes the whole true, it is the atom or
-- the rest; where its being false makes the whole false, it is the atom and
-- the rest; and the same with the atom's negation. Otherwise the polynomial
-- is @x * t1 + t2@ for its first atom @x@.
data Shape
  = Zero
  | One
  | Atom !Int
  | Not !Shape
  | Join !Shape !Shape
  | Meet !Shape !Shape
  | Xor !Shape !Shape

shape :: Polynomial -> Shape
shape polynomial
  | isZero polynomial = Zero
  | polynomial == 1 = One
  | otherwise = case Set.toList (atoms polynomial) of
      [] -> error "a polynomial with no atoms that is neither zero nor one"
      first : rest -> go first (first : rest)
  where
    go first = \case
      [] ->
        let (t1, t2) = factor first polynomial
         in xor (meet (Atom first) (shape t1)) (shape t2)
      x : rest
        | high == 1 -> join (Atom x) (shape low)
        | isZero low -> meet (Atom x) (shape high)
        | low == 1 -> join (Not (Atom x)) (shape high)
        | isZero high -> meet (Not (Atom x)) (shape low)
        | otherwise -> go first rest
        where
          high = substitute x 1 polynomial
          low = substitute x 0 polynomial
    join left Zero = left
    join left right = Join left right
    meet left One = left
    meet left right = Meet left right
    xor left Zero = left
    xor left One = negation left
    xor left right = Xor left right
    negation = \case
      Not inner -> inner
      inner -> Not inner

inc :: Polynomial -> Polynomial
inc x = x + 1

-- |
-- A polynomial as @x * t1 + t2@, for an atom @x@ that is in neither @t1@
-- nor @t2@: @(t1, t2)@.
factor :: Int -> Polynomial -> (Polynomial, Polynomial)
factor x (Polynomial terms) =
  ( Polynomial (Set.map (Set.delete x) (Set.filter (Set.member x) terms)),
    Polynomial (Set.filter (Set.notMember x) terms)
  )

-- |
-- An atom given a value.
substitute :: Int -> Polynomial -> Polynomial -> Polynomial
substitute x value polynomial =
  let (t1, t2) = factor x polynomial
   in value * t1 + t2

-- |
-- A problem that has to be zero whatever an atom is, as one with an atom
-- that stands for itself does: it is zero both where the atom is false and
-- where it is true. Aith did this with a type variable that was going out
-- of scope (its @booleanConstantElimination@).
eliminate :: Int -> Polynomial -> Polynomial
eliminate x polynomial = combine [substitute x 0 polynomial, substitute x 1 polynomial]

-- |
-- Solve for a single unknown @x@ in a problem @e@ that is to be zero: the
-- problem left over, which does not have @x@ in it, and the answer for @x@,
-- which has @x@ in it where @x@ may still be anything.
solveStep :: Int -> Polynomial -> (Polynomial, Polynomial)
solveStep x e =
  let (t1, t2) = factor x e
   in (inc t1 * t2, inc t1 * atom x + t2)

-- |
-- Combine a set of problems into a single one: they are all zero if and
-- only if it is.
combine :: [Polynomial] -> Polynomial
combine problems = inc (foldl' (*) 1 (map inc problems))

-- |
-- Solve a set of problems for zero, for some unknowns. The unknown that is
-- in the fewest problems is solved for first, as in Freddy's: the problems
-- it is in are combined into one and solved for it, and the rest are
-- solved with what is left of that one. Each answer is given to @answer@ when it is found,
-- with the unknown that may still be anything in it made a new one by
-- @fresh@ if it is in it. What is left over has none of the unknowns in it,
-- and is zero only if the problems are solved.
solve ::
  (Monad m) =>
  (Int -> m Int) ->
  (Int -> Polynomial -> m ()) ->
  [Int] ->
  [Polynomial] ->
  m [Polynomial]
solve fresh answer = go
  where
    go unknowns problems = case filter (not . isZero) problems of
      [] -> pure []
      problems -> case [x | x <- unknowns, any (Set.member x . atoms) problems] of
        [] -> pure problems
        unknowns -> do
          -- Of those in as few, the one that was numbered last goes first.
          -- A region is often written as the one it is about joined with
          -- the rest, as in @r \\/ s@, and working out the rest first
          -- leaves the answer for the one it is about plain: @r@ is some
          -- part of what it is made the same as.
          let count x = (length (filter (Set.member x . atoms) problems), negate x)
              x = head (sortOn count unknowns)
              (simple, rest) = split x problems
              (simple', solution) = solveStep x (combine simple)
          solution <-
            if Set.member x (atoms solution)
              then do
                x' <- fresh x
                pure (substitute x (atom x') solution)
              else pure solution
          answer x solution
          go (filter (/= x) unknowns) (simple' : rest)
    split x problems = (filter (Set.member x . atoms) problems, filter (Set.notMember x . atoms) problems)
