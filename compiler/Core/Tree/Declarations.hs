{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The declarations of one scope in Core, a module's, a @let@'s or a
-- @where@'s: its terms, its types and what goes with them, and the
-- instances that go with each type declaration. Also the order in which a
-- @let@'s strict terms are evaluated, and the check that none of them uses
-- itself before it is made.
module Core.Tree.Declarations where

import qualified Core.Substitute as Substitute
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.Declaration (Declaration)
import qualified Core.Tree.Declaration as Declaration
import Core.Tree.Expression (Expression)
import qualified Core.Tree.Expression as Expression
import Core.Tree.Statements (Statements)
import qualified Core.Tree.Statements as Statements
import qualified Core.Tree.Type as Type
import Core.Tree.TypeLambda (TypeLambda, TypeLambdaOver (..))
import Core.Tree.Instance (Instance)
import qualified Core.Tree.Instance as Instance
import Core.Tree.TypeDeclaration (TypeDeclaration)
import qualified Core.Tree.TypeDeclaration as TypeDeclaration
import Core.Tree.TypeDeclarationExtra (TypeDeclarationExtra)
import qualified Core.Tree.TypeDeclarationExtra as TypeDeclarationExtra
import Data.Functor.Identity (Identity (..))
import Data.Map (Map)
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import Data.Void (Void)
import Error (strictRecursive)
import qualified Data.Set as Set
import qualified Semantic.Index.Term as Term
import qualified Semantic.Index.Type2 as Type2
import Semantic.Layout (Normal)
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.Declaration as Semantic.Declaration
import qualified Semantic.Tree.Declarations as Semantic

data Declarations scope = Declarations
  { terms :: !(Vector (Declaration scope)),
    types :: !(Vector (TypeDeclaration scope)),
    typeExtras :: !(Vector (TypeDeclarationExtra scope)),
    classInstances :: !(Vector (Map (Type2.Index scope) (Instance scope))),
    dataInstances :: !(Vector (Map (Type2.Index scope) (Instance scope)))
  }
  deriving (Show)

-- |
-- Whether some definitions are none at all: what a @where@ that was not
-- written comes to.
none :: Declarations scope -> Bool
none Declarations {terms, types, typeExtras, classInstances, dataInstances} =
  null terms && null types && null typeExtras && null classInstances && null dataInstances

instance Shift0.Functor Declarations where
  map = Shift.mapDefault

instance Shift.Functor Declarations where
  map = Substitute.mapDefault

instance Substitute.Functor Declarations where
  map category Declarations {terms, types, typeExtras, classInstances, dataInstances} =
    Declarations
      { terms = Substitute.map category <$> terms,
        types = Substitute.map category <$> types,
        typeExtras = Substitute.map category <$> typeExtras,
        classInstances =
          Substitute.mapInstances category . fmap (Substitute.map category) <$> classInstances,
        dataInstances =
          Substitute.mapInstances category . fmap (Substitute.map category) <$> dataInstances
      }

simplify :: Semantic.Declarations Identity Void locality Identity Normal Check scope -> Declarations scope
simplify
  Semantic.Declarations
    { terms,
      types,
      typeExtras,
      classInstances,
      dataInstances
    } =
    Declarations
      { terms = Declaration.simplify <$> terms,
        types = TypeDeclaration.simplify <$> types,
        typeExtras = TypeDeclarationExtra.simplify . runIdentity . runIdentity <$> typeExtras,
        classInstances = fmap Instance.simplify <$> classInstances,
        dataInstances = fmap Instance.simplify <$> dataInstances
      }

single :: Declaration scope -> Declarations scope
single term =
  Declarations
    { terms = Vector.singleton term,
      types = Vector.empty,
      typeExtras = Vector.empty,
      dataInstances = Vector.empty,
      classInstances = Vector.empty
    }

-- |
-- The declarations of a @let@ or a @where@, simplified, once none of their
-- strict terms is found to use itself before it is made (see 'recursive').
local ::
  Semantic.Declarations Identity Void locality Identity Normal Check (Scope.Declaration ':+ scope) ->
  Declarations (Scope.Declaration ':+ scope)
local declarations@Semantic.Declarations {terms = written} =
  foldr seq simplified [strictRecursive position | (position, True) <- zip positions (recursive simplified)]
  where
    simplified = simplify declarations
    positions = [position | Semantic.Declaration.Declaration {position} <- Vector.toList written]

-- |
-- Whether a term is strict: whether its scheme gives it a levity that is not
-- lazy. One whose levity is a variable, as in a class's default, counts as
-- strict, as it may turn out to be. One that requires something is a
-- function of the evidence for it, and is never strict.
strict :: Declaration scope -> Bool
strict Declaration.Declaration {definition = TypeLambdaOver {constraints}} = case constraints of
  Value {levity = Type.Constructor Type2.Lazy} -> False
  Value {} -> True
  Constraints {} -> False

-- |
-- Whether a term is a lambda, or a function written with its arguments.
lambda :: Declaration scope -> Bool
lambda Declaration.Declaration {definition = TypeLambdaOver {result}} = case result of
  Expression.Lambda {} -> True
  Expression.Uncurried {} -> True
  _ -> False

-- |
-- How far to look for the terms a definition uses: only where evaluating it
-- gets to them at once, or anywhere, inside lambdas too.
data Depth = Immediate | Anywhere
  deriving (Eq)

-- |
-- For each term of a @let@, the terms of the same @let@ it uses. Looking
-- 'Immediate'ly, those are the ones evaluating it would get to at once:
-- anywhere but inside a lambda, or a function written with its arguments,
-- that is not called where it is written. What is given to a constructor or
-- a function counts, though it may be held lazily, as does what another
-- definition inside it uses.
uses :: Depth -> Declarations (Scope.Declaration ':+ scope) -> Vector [Int]
uses depth Declarations {terms} = Vector.map (\Declaration.Declaration {definition} -> typeLambdaUses depth top definition) terms
  where
    top :: Term.Index (Scope.Declaration ':+ scope) -> [Int]
    top = \case
      Term.Declaration index -> [index]
      _ -> []

-- |
-- Under a binder, a variable of the scope outside it.
under :: (Term.Index scope -> [Int]) -> Term.Index (inner ':+ scope) -> [Int]
under look = \case
  Term.Shift index -> look index
  _ -> []

typeLambdaUses :: Depth -> (Term.Index scope -> [Int]) -> TypeLambda scope -> [Int]
typeLambdaUses depth look TypeLambdaOver {constraints, result} = case (depth, constraints) of
  (_, Value {}) -> expressionUses depth (under look) result
  -- What requires something is a function of the evidence for it.
  (Immediate, Constraints {}) -> []
  (Anywhere, Constraints {}) -> expressionUses depth (under look) result

expressionUses :: Depth -> (Term.Index scope -> [Int]) -> Expression scope -> [Int]
expressionUses depth look = \case
  Expression.Variable {variable} -> look variable
  Expression.Constructor {arguments} -> foldMap (typeLambdaUses depth look) arguments
  Expression.Selector {argument} -> expressionUses depth look argument
  Expression.Method {} -> []
  Expression.Integer {} -> []
  Expression.Unboxed {} -> []
  Expression.Character {} -> []
  Expression.Let {declarations, letBody} ->
    let inner = under look
     in nestedUses depth inner declarations ++ expressionUses depth inner letBody
  Expression.Lambda {body} -> case depth of
    Immediate -> []
    Anywhere -> expressionUses depth (under look) body
  -- A lambda that is called where it is written, as a case is, runs at once.
  Expression.Call {function = Expression.Lambda {body}, argument} ->
    expressionUses depth (under look) body ++ expressionUses depth look argument
  Expression.Call {function, argument} ->
    expressionUses depth look function ++ expressionUses depth look argument
  -- A function of a scheme's parameters is a lambda.
  Expression.Uncurried {uncurried} -> case depth of
    Immediate -> []
    Anywhere -> expressionUses depth look uncurried
  Expression.Saturated {saturated, given} ->
    expressionUses depth look saturated ++ foldMap (expressionUses depth look) given
  Expression.Join {statements} -> statementsUses depth look statements
  Expression.Wrap {wrapped} -> typeLambdaUses depth look wrapped
  Expression.Unwrap {expression = inner} -> expressionUses depth look inner
  Expression.Dictionary {} -> []
  Expression.Run {imperative} -> expressionUses depth look imperative
  Expression.Helper {} -> []
  Expression.Foreign {} -> []
  Expression.ForeignExport {exported} -> expressionUses depth look exported
  Expression.Generalized {definition} -> typeLambdaUses depth look definition

statementsUses :: Depth -> (Term.Index scope -> [Int]) -> Statements scope -> [Int]
statementsUses depth look = \case
  Statements.Done {done} -> expressionUses depth look done
  Statements.Bind {check, thenx} ->
    expressionUses depth look check ++ statementsUses depth (under look) thenx
  Statements.Let {declarations, letBody} ->
    let inner = under look
     in nestedUses depth inner declarations ++ statementsUses depth inner letBody
  Statements.LetOne {declaration, body} ->
    typeLambdaUses depth look declaration ++ statementsUses depth (under look) body
  Statements.LetStrict {forced = value, body} ->
    expressionUses depth look value ++ statementsUses depth (under look) body
  Statements.Branch {left, right} ->
    statementsUses depth look left ++ statementsUses depth look right
  Statements.Bottom -> []

nestedUses :: Depth -> (Term.Index scope -> [Int]) -> Declarations scope -> [Int]
nestedUses depth look Declarations {terms} =
  foldMap (\Declaration.Declaration {definition} -> typeLambdaUses depth look definition) terms

-- |
-- For each term of a @let@, whether it is strict and gets back to itself
-- from what it uses at once: such a term would be used before it is made,
-- and is refused.
--
-- A strict term that is a lambda, or a function written with its
-- arguments, may use itself: it is a value already, and what it uses is
-- only used when it is called, so the walk starts from what it uses at
-- once, which is nothing. For any other strict term the walk starts from
-- everything its right-hand side uses, inside lambdas and the definitions
-- of a @let@ or @where@ inside it too, since a function defined there may
-- be called while the term is made, as in
--
-- > a :: !Int
-- > a = let f k = a + k in f 0
--
-- From there on everything each term it gets to uses is followed, inside
-- lambdas too: a function the strict term calls runs its body then, and a
-- value it gets to may hold a function it calls. So in
--
-- > a :: !Int
-- > a = f 0
-- > f k = a + k
--
-- @a@ gets to @f@, and @f@ to @a@, and @a@ is refused, though @f@ only
-- uses it inside its arguments. That is more than is needed where such a
-- function is never called, but it is what is meant by strict terms being
-- made in an order that is not recursive. Lazy terms are not checked: they
-- may use each other as they like.
recursive :: Declarations (Scope.Declaration ':+ scope) -> [Bool]
recursive declarations@Declarations {terms} =
  [ strict term && index `Set.member` reach (start Vector.! index)
  | (index, term) <- zip [0 ..] (Vector.toList terms)
  ]
  where
    start = Vector.zipWith3 pick terms immediate anywhere
      where
        pick term atOnce inside
          | lambda term = atOnce
          | otherwise = inside
    immediate = uses Immediate declarations
    anywhere = uses Anywhere declarations
    reach = go Set.empty
      where
        go seen = \case
          [] -> seen
          next : rest
            | next `Set.member` seen -> go seen rest
            | otherwise -> go (Set.insert next seen) (anywhere Vector.! next ++ rest)

-- |
-- The terms of a @let@ in groups, in the order they are made where the
-- @let@ is entered: each group after the groups of the terms it uses,
-- anywhere in it, so that a function a strict term calls on the way finds
-- what that function uses made already. A group is the terms that use each
-- other, in the order they are written; most are of one term. A strict term
-- can only be in a group with others, or use itself, where it is a lambda
-- or a function with arguments (see 'recursive'). A strict
-- term that is a group of its own and does not use itself is evaluated, and
-- bound to its value, in its place.
groups :: Declarations (Scope.Declaration ':+ scope) -> [[Int]]
groups declarations@Declarations {terms} = [group | (index, group) <- placed, index == final group]
  where
    edges = uses Anywhere declarations
    count = length terms
    -- The terms each term gets to, itself among them only through a cycle.
    reaches = Vector.generate count $ \index -> reach (edges Vector.! index)
    reach = go Set.empty
      where
        go seen = \case
          [] -> seen
          next : rest
            | next `Set.member` seen -> go seen rest
            | otherwise -> go (Set.insert next seen) (edges Vector.! next ++ rest)
    together index other = index == other || (other `Set.member` (reaches Vector.! index) && index `Set.member` (reaches Vector.! other))
    -- Each term once its uses are finished with, as a depth-first walk that
    -- starts from each term in turn finishes them. A group's terms all come
    -- after the groups it uses, and the last of them to finish is where the
    -- group is placed.
    finished = reverse (snd (foldl visit (Set.empty, []) [0 .. count - 1]))
    visit (seen, done) index
      | index `Set.member` seen = (seen, done)
      | otherwise =
          let (seen', done') = foldl visit (Set.insert index seen, done) (edges Vector.! index)
           in (seen', index : done')
    placed =
      [ (index, [other | other <- [0 .. count - 1], together index other])
      | index <- finished
      ]
    final group = case reverse [index | index <- finished, index `elem` group] of
      [] -> error "a group with no terms"
      index : _ -> index

-- |
-- Whether a term uses itself, through lambdas or not.
selfUsing :: Declarations (Scope.Declaration ':+ scope) -> Int -> Bool
selfUsing declarations index = index `elem` (uses Anywhere declarations Vector.! index)
