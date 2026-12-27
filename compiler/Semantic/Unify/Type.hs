{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The unifier. Types while they are checked have unknowns ('Logical') in
-- them: boxes in 'STRef's that are filled in as types are made the same.
-- Besides 'unify', here are checking kinds, the occurs check, carrying
-- what classes ask of an unknown until it is worked out, learning what a
-- match on a constructor tells of a type ('refine'), and moving types out
-- of a scope.
module Semantic.Unify.Type where

import Control.Monad (foldM, when, zipWithM, zipWithM_)
import Control.Monad.ST (ST)
import qualified Core.Substitute as Substitute
import qualified Core.Tree.Constraint as Required (ConstraintF (..))
import Core.Tree.Constraints (ConstraintsF (..), ParameterF (..))
import Core.Tree.Forall (ForallOver (..))
import qualified Core.Tree.Forall as Forall (logicals, mono)
import Core.Tree.Type (TypeF (..))
import qualified Core.Tree.Type as Simple (Type)
import qualified Core.Tree.Type as Levity (boxed, lazy, typex)
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (for_, toList, traverse_)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (isNothing)
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import Data.Traversable (for)
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector (empty)
import Data.Void (Void)
import Error (lazyUnboxed, unsupportedFeatureConstraintedTypeDefaulting)
import qualified Semantic.Check.Binding.Local as Local (LocalBinding (..))
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Context as Context
import qualified Semantic.Check.Binding.Local as Local (Equality (..))
import qualified Semantic.Index.Local as Local.Index (Index)
import qualified Semantic.Check.Mask as Mask
import qualified Semantic.Index.Local as Local (partialUnshift)
import qualified Semantic.Index.Table.Local as Local.Table
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..), Local, Singleton (..))
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import {-# SOURCE #-} Semantic.Unify.Error (Error (..), abort)
import {-# SOURCE #-} Semantic.Unify.Region (regional, unifyRegion)
import Semantic.Unify.Evidence (Evidence)
import qualified Semantic.Unify.Evidence as Evidence (unify, unshift)
import {-# SOURCE #-} Semantic.Unify.Type1 (constrainWith)
import Syntax.Position (Position)
import Prelude hiding (Functor, head, map)

type Type s scope = TypeF (Logical s scope) scope

data Logical s scopes where
  Box :: !(STRef s (Box s scopes)) -> Logical s scopes
  -- |
  -- Bring a type from a higher scope into current scope
  Shift :: !(Logical s scopes) -> Logical s (scope ':+ scopes)

data Box s scope
  = Unsolved
      { kind :: !(Type s scope),
        -- | What is asked of the variable, by class. A class may be
        -- asked of it more than once, given different arguments.
        constraints :: !(Map (Type2.Index scope) [Delay s scope]),
        erasure :: !Mask.Erasure
      }
  | Solved !(Type s scope)
  | -- | A type that stands for itself alone: a type variable of a
    -- constructor that is not the type of anything outside it, where the
    -- constructor is matched on. Nothing is known of it but that it is some
    -- type, so it is the same as itself and as nothing else, and it is
    -- never worked out to be anything.
    Skolem {kind :: !(Type s scope)}

data Delay s scope = Delay
  { arguments :: [Type s scope],
    evidence :: Evidence s scope,
    -- | A class asked of a region that is made with the operators of
    -- regions and has unknowns in it is asked of the whole region, which is
    -- this, again once this unknown is worked out (see
    -- "Semantic.Unify.Type1"). It is not asked of this unknown alone, and
    -- there are no arguments.
    ofRegion :: Maybe (Type s scope)
  }

instance Shift0.Functor (Logical s) where
  map category index = case category of
    Shift0.Id -> index
    Shift0.Shift -> Shift index
    after Shift0.:. before -> Shift0.map after (Shift0.map before index)

fresh :: Type s scope -> ST s (Type s scope)
fresh kind = do
  box <- newSTRef $! Unsolved {kind, constraints = Map.empty, erasure = Mask.Erased}
  pure $ Logical $ Box box

-- |
-- A new type that stands for itself alone: see 'Skolem'.
skolem :: Type s scope -> ST s (Type s scope)
skolem kind = do
  box <- newSTRef $! Skolem {kind}
  pure $ Logical $ Box box

-- |
-- New unknowns for the variables of a scheme, whose kinds may name each
-- other (see 'telescope').
freshes :: Strict.Vector (TypeF (Logical s scope) (Local ':+ scope)) -> ST s (Strict.Vector (Type s scope))
freshes = telescope (\kind -> Unsolved {kind, constraints = Map.empty, erasure = Mask.Erased})

-- |
-- New types that stand for themselves alone, for the variables of a scheme.
skolems :: Strict.Vector (TypeF (Logical s scope) (Local ':+ scope)) -> ST s (Strict.Vector (Type s scope))
skolems = telescope (\kind -> Skolem {kind})

-- | Unify two types
--
-- The first argument is the expected type.
-- The second argument is the actual type.
--
-- Both arguments must be well kinded, though they may have different kinds.
-- Alternatively, they may be untypeable, in which case they never unify with
-- unification variables and instead only do syntatic equality.
unify :: forall s scope. Context s scope -> Position -> Type s scope -> Type s scope -> ST s ()
unify context_ position term1_ term2_ = unifyWith context_ term1_ term2_
  where
    unifyWith ::
      forall scope.
      Context s scope ->
      Type s scope ->
      Type s scope ->
      ST s ()
    unifyWith context = unify
      where
        unify ::
          Type s scope ->
          Type s scope ->
          ST s ()
        unify term term' = do
          -- Regions made with the operators of regions are made the same
          -- by Boolean unification.
          region <- regional term
          region' <- regional term'
          if region || region'
            then unifyRegion context position term term'
            else types term term'
        types term term' = do
          left <- hidden term
          right <- hidden term'
          case (left, right) of
            (Nothing, Nothing) -> plain term term'
            (Just logical, Just logical') | same logical logical' -> pure ()
            -- One that is known here to be some type is that type.
            (Just logical, _) | Just known <- equatedHidden context logical -> unify known term'
            (_, Just logical') | Just known <- equatedHidden context logical' -> unify term known
            (Just _, Just _) -> mismatch
            (Just _, Nothing) -> against term term'
            (Nothing, Just _) -> against term' term
        -- A type that stands for itself alone against one that does not. An
        -- unknown is made to be it, and nothing else is the same as it.
        against :: Type s scope -> Type s scope -> ST s ()
        against rigid = \case
          Logical logical ->
            solution logical >>= \case
              Just known -> unify rigid known
              Nothing -> assign logical rigid
          Variable index | Just known <- equated context index -> unify rigid known
          _ -> mismatch
        assign :: Logical s scope -> Type s scope -> ST s ()
        assign (Box reference) term =
          readSTRef reference >>= \case
            Unsolved {kind, constraints, erasure} -> do
              occurs context position erasure reference term
              typeCheck context position kind term
              reconstrain context position reference constraints term
              writeSTRef reference $ Solved term
            Solved {} -> error "assigned twice"
            Skolem {} -> error "assigned to a type that stands for itself"
        assign (Shift logical) term = do
          term <- unshift context position term
          unifyWith (Shift0.unshift context) (Logical logical) term
        plain ::
          Type s scope ->
          Type s scope ->
          ST s ()
        plain (Logical (Box reference)) (Logical (Box reference'))
          | reference == reference' = pure ()
          | otherwise = do
              box <- readSTRef reference
              box' <- readSTRef reference'
              combine box box'
          where
            combine (Solved term) (Solved term') = unify term term'
            combine (Solved (Logical logical)) Unsolved {} = do
              unify (Logical logical) (Logical (Box reference'))
            combine Unsolved {} (Solved (Logical logical')) = do
              unify (Logical (Box reference)) (Logical logical')
            combine (Solved term) Unsolved {kind, constraints, erasure} = do
              occurs context position erasure reference' term
              typeCheck context position kind term
              reconstrain context position reference' constraints term
              writeSTRef reference' $! Solved term
            combine Unsolved {kind, constraints, erasure} (Solved term') = do
              occurs context position erasure reference term'
              typeCheck context position kind term'
              reconstrain context position reference constraints term'
              writeSTRef reference $! Solved term'
            combine
              Unsolved {kind = kind1, constraints = constraints1, erasure = erasure1}
              Unsolved {kind = kind2, constraints = constraints2, erasure = erasure2}
                | constraints1 <- fmap pure constraints1,
                  constraints2 <- fmap pure constraints2,
                  -- What is asked of both, given the same arguments, is
                  -- asked once. The rest is asked as well.
                  let merge left right = do
                        left <- left
                        right <- right
                        let add known delay@Delay {arguments = arguments2, evidence = evidence2, ofRegion = within2} = do
                              found <- case within2 of
                                Nothing -> firstM (\Delay {arguments = arguments1, ofRegion = within1} -> (isNothing within1 &&) <$> sameAll arguments1 arguments2) known
                                Just _ -> pure Nothing
                              case found of
                                Just Delay {evidence = evidence1} -> do
                                  Evidence.unify context position evidence1 evidence2
                                  pure known
                                Nothing -> pure (known ++ [delay])
                        foldM add left right =
                    do
                      Semantic.Unify.Type.unify context position kind1 kind2
                      constraints <- sequence $ Map.unionWith merge constraints1 constraints2
                      writeSTRef reference' $! Unsolved {kind = kind1, constraints, erasure = erasure1 <> erasure2}
                      writeSTRef reference $! Solved (Logical (Box reference'))
            combine Skolem {} _ = error "plain unification of a type that stands for itself"
            combine _ Skolem {} = error "plain unification of a type that stands for itself"
        plain (Logical (Box reference)) term' =
          readSTRef reference >>= \case
            Unsolved {kind, constraints, erasure} -> do
              occurs context position erasure reference term'
              typeCheck context position kind term'
              reconstrain context position reference constraints term'
              writeSTRef reference $ Solved term'
            Solved term -> unify term term'
            Skolem {} -> error "plain unification of a type that stands for itself"
        plain term (Logical (Box reference')) =
          readSTRef reference' >>= \case
            Unsolved {kind, constraints, erasure} -> do
              occurs context position erasure reference' term
              typeCheck context position kind term
              reconstrain context position reference' constraints term
              writeSTRef reference' $ Solved term
            Solved term' -> unify term term'
            Skolem {} -> error "plain unification of a type that stands for itself"
        -- Types involving a higher scope must be solved in said scope.
        -- One that has been solved already is the type it was found to be,
        -- and is taken as that here, where more may be known of the type
        -- variables in it than is known further out.
        plain (Logical (Shift logical)) term' =
          solution logical >>= \case
            Just term -> unify (Type.Substitute.shift term) term'
            Nothing -> do
              term' <- unshift context position term'
              unifyWith (Shift0.unshift context) (Logical logical) term'
        plain term (Logical (Shift logical)) =
          solution logical >>= \case
            Just term' -> unify term (Type.Substitute.shift term')
            Nothing -> do
              term <- unshift context position term
              unifyWith (Shift0.unshift context) term (Logical logical)
        plain (Variable index) (Variable index')
          | index == index' = pure ()
        -- A variable that is known here to be some type is that type.
        plain (Variable index) term'
          | Just known <- equated context index = unify known term'
        plain term (Variable index')
          | Just known <- equated context index' = unify term known
        plain (Constructor index) (Constructor index')
          | index == index' = pure ()
          | otherwise = mismatch
        -- An ST arrow is a function whose result is an action in its
        -- region. Two ST arrows are made the same as they are written.
        plain term term'
          | Just function <- stArrow term, Nothing <- stArrow term' = unify function term'
          | Nothing <- stArrow term, Just function' <- stArrow term' = unify term function'
        plain (Call term1 term2) (Call term1' term2') = do
          unify term1 term1'
          unify term2 term2'
        plain (Function multiplicity type1 type2) (Function multiplicity' type1' type2') = do
          unify multiplicity multiplicity'
          unify type1 type1'
          unify type2 type2'
        -- The arrow written alone, @(->)@, is that of a plain function.
        plain (Function multiplicity type1 type2) (Call function' type2') = do
          typeCheck context position Levity.typex type1
          typeCheck context position Levity.typex type2
          unify multiplicity (Constructor Type2.MultiplicityMany)
          unify (Call (Constructor Type2.Arrow) type1) function'
          unify type2 type2'
        plain (Call function type2) (Function multiplicity' type1' type2') = do
          typeCheck context position Levity.typex type1'
          typeCheck context position Levity.typex type2'
          unify (Constructor Type2.MultiplicityMany) multiplicity'
          unify function (Call (Constructor Type2.Arrow) type1')
          unify type2 type2'
        plain (SchemeFunction multiplicity scheme result) (SchemeFunction multiplicity' scheme' result') = do
          unify multiplicity multiplicity'
          schemes scheme scheme'
          unify result result'
        -- A scheme that is only a type at a levity is the same as a plain
        -- function's parameter if the levity is lazy. A strict function,
        -- @!a -> b@, is a function whose parameter's scheme is @!a@, and is
        -- the same as no plain function: "Semantic.Check.Subsume" says
        -- where one can be used for the other.
        plain (SchemeFunction multiplicity scheme result) (Function multiplicity' parameter' result')
          | Just (levity, parameter) <- valued scheme = do
              unify multiplicity multiplicity'
              unify levity Levity.lazy
              unify parameter parameter'
              unify result result'
        plain (Function multiplicity parameter result) (SchemeFunction multiplicity' scheme' result')
          | Just (levity', parameter') <- valued scheme' = do
              unify multiplicity multiplicity'
              unify Levity.lazy levity'
              unify parameter parameter'
              unify result result'
        -- A plain function whose parameter is a type with a forall of its
        -- own is a function whose parameter has that scheme.
        plain (SchemeFunction multiplicity scheme result) (Function multiplicity' parameter' result')
          | Nothing <- valued scheme = do
              unify multiplicity multiplicity'
              unify (Quantified scheme) parameter'
              unify result result'
        plain (Function multiplicity parameter result) (SchemeFunction multiplicity' scheme' result')
          | Nothing <- valued scheme' = do
              unify multiplicity multiplicity'
              unify parameter (Quantified scheme')
              unify result result'
        plain (Quantified scheme) (Quantified scheme') = schemes scheme scheme'
        plain (Type universe) (Type universe') = do
          unify universe universe'
        plain Constraint Constraint = pure ()
        plain (Small representation) (Small representation') = unify representation representation'
        plain Large Large = pure ()
        plain Universe Universe = pure ()
        plain Levity Levity = pure ()
        plain Multiplicity Multiplicity = pure ()
        plain Representation Representation = pure ()
        plain _ _ = mismatch
        -- Two schemes are the same if they are the same whatever their
        -- variables are: each is taken at the same new types, which stand for
        -- themselves alone, and nothing from outside may be made one of those.
        schemes ::
          ForallOver TypeF (Logical s scope) scope ->
          ForallOver TypeF (Logical s scope) scope ->
          ST s ()
        schemes
          scheme@ForallOver {parameters, constraints, equations, result}
          scheme'@ForallOver {parameters = parameters', constraints = constraints', equations = equations', result = result'}
            | length parameters /= length parameters' = mismatch
            -- What two schemes say are the same type has to be said alike.
            | length equations /= length equations' = mismatch
            | otherwise = do
                own <- telescope (\kind -> Skolem {kind}) parameters
                let at = instanced own
                zipWithM_ unify (at <$> toList parameters) (at <$> toList parameters')
                case (constraints, constraints') of
                  (Value {levity}, Value {levity = levity'}) -> unify levity levity'
                  (Constraints required given, Constraints required' given')
                    | length required == length required',
                      length given == length given' -> do
                        zipWithM_ (requires at) (toList required) (toList required')
                        -- The parameters are the same if their schemes are.
                        zipWithM_ (\Parameter {scheme} Parameter {scheme = scheme'} -> schemes (atScheme own scheme) (atScheme own scheme')) (toList given) (toList given')
                  _ -> mismatch
                for_ (zip (toList equations) (toList equations')) $ \((left, right), (left', right')) -> do
                  unify (at left) (at left')
                  unify (at right) (at right')
                unify (at result) (at result')
                traverse_
                  (sealed context position (toList own) . Logical)
                  (Forall.logicals scheme ++ Forall.logicals scheme')
        requires at Required.Constraint {classx, head, arguments} Required.Constraint {classx = classx', head = head', arguments = arguments'}
          | classx == classx', head == head', length arguments == length arguments' =
              zipWithM_ unify (at <$> toList arguments) (at <$> toList arguments')
          | otherwise = mismatch

    mismatch :: ST s ()
    mismatch = abort position (Unify context_ term1_ term2_)

-- |
-- A scheme under the variables of another, with those variables given.
atScheme :: Strict.Vector (Type s scope) -> ForallOver TypeF (Logical s scope) (Local ':+ scope) -> ForallOver TypeF (Logical s scope) scope
atScheme types =
  Type.Substitute.map
    Type.Substitute.Category
      { mapType = id,
        category = Substitute.SubstituteLocal Shift.Id (Substitute.Types types) Singleton
      }

-- |
-- A type under the variables of a scheme, with those variables given.
instanced :: Strict.Vector (Type s scope) -> TypeF (Logical s scope) (Local ':+ scope) -> Type s scope
instanced types =
  Type.Substitute.map
    Type.Substitute.Category
      { mapType = id,
        category = Substitute.SubstituteLocal Shift.Id (Substitute.Types types) Singleton
      }

-- |
-- What a scheme is if it has no variables of its own and requires nothing:
-- its levity, and its type.
valued :: ForallOver TypeF (Logical s scope) scope -> Maybe (Type s scope, Type s scope)
valued ForallOver {parameters, constraints = Value {levity}, equations, result}
  | null parameters, null equations = Just (levity, instanced Strict.Vector.empty result)
valued _ = Nothing

-- |
-- What a type variable is known to be where this is: see 'Local.Equality'.
equated :: Context s scope -> Local.Index.Index scope -> Maybe (Type s scope)
equated Context {equalities} index = case [typex | Local.Equality index' typex <- equalities, index' == index] of
  typex : _ -> Just typex
  [] -> Nothing

-- |
-- What a type that stands for itself alone is known to be where this is.
equatedHidden :: Context s scope -> Logical s scope -> Maybe (Type s scope)
equatedHidden Context {equalities} logical =
  case [typex | Local.Hidden logical' typex <- equalities, same logical logical'] of
    typex : _ -> Just typex
    [] -> Nothing

-- |
-- Take in what a match tells of a type its own constructor hides, if this
-- is that, and say whether it was. Such a type is only ever met inside the
-- match, and there it is what the match says it is: it need not be kept
-- as something known for the branch, and is made to be that type for good.
-- The type may then be part of the types that are seen from outside, as
-- the type it is.
--
-- > Reach :: Collected s scopes -> Collected s (scope ':+ scopes)
--
-- matched against a @Collected s (a ':+ b)@ hides nothing: its @scopes@ is
-- @b@.
absorb :: [Type s scope] -> Local.Equality s scope -> ST s Bool
absorb own = \case
  Local.Hidden logical@(Box reference) typex
    | any (is logical) own -> do
        writeSTRef reference $! Solved typex
        pure True
  _ -> pure False
  where
    is logical = \case
      Logical other -> same logical other
      _ -> False

-- |
-- Whether two unknowns are the one unknown.
same :: Logical s scope -> Logical s scope -> Bool
same (Box reference) (Box reference') = reference == reference'
same (Shift logical) (Shift logical') = same logical logical'
same _ _ = False

-- |
-- A type that stands for itself alone, if a type is one, however it was
-- come by.
hidden :: Type s scope -> ST s (Maybe (Logical s scope))
hidden = \case
  Logical logical ->
    solution logical >>= \case
      Just typex -> hidden typex
      Nothing -> do
        rigid <- rigid logical
        pure (if rigid then Just logical else Nothing)
  _ -> pure Nothing
  where
    rigid :: Logical s scope' -> ST s Bool
    rigid = \case
      Box reference ->
        readSTRef reference >>= \case
          Skolem {} -> pure True
          _ -> pure False
      Shift logical -> rigid logical

-- |
-- Check that none of some types that stand for themselves alone is part of
-- a type. They are what a constructor hides, and the type is one that is
-- seen from outside the match on that constructor, where there is no saying
-- what they are.
sealed :: forall s scope. Context s scope -> Position -> [Type s scope] -> Type s scope -> ST s ()
sealed context position own typex = do
  found <- part typex
  when found $ abort position (Escape context typex)
  where
    part :: Type s scope -> ST s Bool
    part = \case
      Logical logical ->
        solution logical >>= \case
          Just known -> part known
          Nothing -> pure (any (is logical) own)
      Call function argument -> either (part function) (part argument)
      Function multiplicity argument result -> either (part multiplicity) (either (part argument) (part result))
      SchemeFunction multiplicity scheme result -> either (part multiplicity) (foldr (either . part . Logical) (part result) (Forall.logicals scheme))
      Quantified scheme -> foldr (either . part . Logical) (pure False) (Forall.logicals scheme)
      Type universe -> part universe
      Small representation -> part representation
      _ -> pure False
    is logical = \case
      Logical other -> same logical other
      _ -> False
    either left right = do
      left <- left
      if left then pure True else right

-- |
-- What is known of a type variable, as it is known one scope further out,
-- if it can be said there: the variable has to be from there, and so does
-- every variable and every unknown in what it is known to be.
lowerEquality :: Local.Equality s (scope' ':+ scope) -> Maybe (Local.Equality s scope)
lowerEquality = \case
  Local.Equality index typex -> Local.Equality <$> Local.partialUnshift Nothing index <*> lower typex
  Local.Hidden (Shift logical) typex -> Local.Hidden logical <$> lower typex
  Local.Hidden (Box _) _ -> Nothing
  -- The evidence is named by the match, and there is no match further out.
  Local.Given {} -> Nothing
  Local.Late waiting -> Just (Local.Late waiting)
  Local.Grouping members ->
    Local.Grouping <$> traverse (\(index, kind) -> (,) <$> Type2.partialUnshift Nothing index <*> lower kind) members
  Local.Expanding index -> Local.Expanding <$> Type2.partialUnshift Nothing index
  where
    lower :: Type s (scope' ':+ scope) -> Maybe (Type s scope)
    lower = \case
      Logical (Shift logical) -> Just (Logical logical)
      Logical (Box _) -> Nothing
      Variable index -> Variable <$> Local.partialUnshift Nothing index
      Constructor index -> Constructor <$> Type2.partialUnshift Nothing index
      Call function argument -> Call <$> lower function <*> lower argument
      Function multiplicity argument result -> Function <$> lower multiplicity <*> lower argument <*> lower result
      -- What is known of a function whose parameter has a scheme is not kept
      -- further out.
      SchemeFunction {} -> Nothing
      Quantified {} -> Nothing
      Type universe -> Type <$> lower universe
      Constraint -> Just Constraint
      Small representation -> Small <$> lower representation
      Large -> Just Large
      Universe -> Just Universe
      Levity -> Just Levity
      Multiplicity -> Just Multiplicity
      Representation -> Just Representation

-- |
-- Match a type that the type of what is taken apart is given against what
-- a constructor says it is given, and say what that tells of the types in
-- the first.
--
-- Where the first has an unknown, the unknown is made what the second has,
-- as when two types are made the same. Where it has a type variable and the
-- second something else, nothing can be made the same: the variable is the
-- signature's and stands for any type. But in the branch the match leads to
-- it is known to be what the constructor says, and that is what is given
-- back, for the branch to be checked with. A type that some constructor
-- hides is like a variable in this.
--
-- If the two differ in a way that cannot be, no value of that constructor
-- has the type that is taken apart, and the branch is never reached: see
-- 'refined'.
refine :: forall s scope. Context s scope -> Position -> Type s scope -> Type s scope -> ST s [Local.Equality s scope]
refine context position left right = fst <$> refined context position left right

-- |
-- The same as 'refine', and whether the two can be the same at all. Where
-- they cannot, what was learnt up to where they differ is given still.
refined :: forall s scope. Context s scope -> Position -> Type s scope -> Type s scope -> ST s ([Local.Equality s scope], Bool)
refined context position left right = do
  impossible <- newSTRef False
  found <- go impossible [] left right
  cannot <- readSTRef impossible
  pure (found, not cannot)
  where
    go :: STRef s Bool -> [Local.Equality s scope] -> Type s scope -> Type s scope -> ST s [Local.Equality s scope]
    go impossible found left right = do
      left <- settled left
      right <- settled right
      leftHidden <- hidden left
      rightHidden <- hidden right
      let Context {equalities} = context
          here = context {equalities = found ++ equalities}
          plain = found <$ unify here position left right
          -- A type cannot be known to be something it is part of: no value
          -- can have it.
          learn equality typex = do
            circular <- within here equality typex
            if circular
              then found <$ writeSTRef impossible True
              else pure (equality typex : found)
          cannot = found <$ writeSTRef impossible True
      case (left, right) of
        _ | Just logical <- leftHidden, Just logical' <- rightHidden, same logical logical' -> pure found
        _ | Just logical <- leftHidden, Just known <- equatedHidden here logical -> go impossible found known right
        _ | Just logical <- rightHidden, Just known <- equatedHidden here logical -> go impossible found left known
        (Variable index, Variable index') | index == index' -> pure found
        (Variable index, _) | Just known <- equated here index -> go impossible found known right
        (_, Variable index') | Just known <- equated here index' -> go impossible found left known
        (Logical _, _) | Nothing <- leftHidden -> plain
        (_, Logical _) | Nothing <- rightHidden -> plain
        _ | Just logical <- rightHidden -> learn (Local.Hidden logical) left
        _ | Just logical <- leftHidden -> learn (Local.Hidden logical) right
        (Variable index, _) -> learn (Local.Equality index) right
        (_, Variable index') -> learn (Local.Equality index') left
        (Call function argument, Call function' argument') -> do
          found <- go impossible found function function'
          go impossible found argument argument'
        (Function multiplicity argument result, Function multiplicity' argument' result') -> do
          found <- go impossible found multiplicity multiplicity'
          found <- go impossible found argument argument'
          go impossible found result result'
        (Function {}, Call {}) -> plain
        (Call {}, Function {}) -> plain
        (SchemeFunction {}, _) -> plain
        (_, SchemeFunction {}) -> plain
        (Quantified {}, _) -> plain
        (_, Quantified {}) -> plain
        (Type universe, Type universe') -> go impossible found universe universe'
        (Small representation, Small representation') -> go impossible found representation representation'
        -- Anything else is either the same on both sides or cannot be.
        (Constructor index, Constructor index') | index == index' -> pure found
        (Constraint, Constraint) -> pure found
        (Large, Large) -> pure found
        (Universe, Universe) -> pure found
        (Levity, Levity) -> pure found
        (Representation, Representation) -> pure found
        _ -> cannot
    -- A type as far as it has been worked out. An unknown from a scope
    -- further out that has been worked out is the type it was found to
    -- be: the type of a variable that was bound further out comes this way.
    settled :: Type s scope -> ST s (Type s scope)
    settled = \case
      Logical logical ->
        solution logical >>= \case
          Just typex -> settled typex
          Nothing -> pure (Logical logical)
      other -> pure other

-- |
-- Whether what would be known to be a type is part of that type.
within ::
  forall s scope.
  Context s scope ->
  (Type s scope -> Local.Equality s scope) ->
  Type s scope ->
  ST s Bool
within context equality typex = part typex
  where
    part :: Type s scope -> ST s Bool
    part = \case
      Logical logical ->
        solution logical >>= \case
          Just known -> part known
          Nothing -> case equality typex of
            Local.Hidden subject _
              | same subject logical -> pure True
              | Just known <- equatedHidden context logical -> part known
            _ -> pure False
      Variable index -> case equality typex of
        Local.Equality subject _ | subject == index -> pure True
        _ | Just known <- equated context index -> part known
        _ -> pure False
      Call function argument -> either (part function) (part argument)
      Function multiplicity argument result -> either (part multiplicity) (either (part argument) (part result))
      SchemeFunction multiplicity scheme result -> either (part multiplicity) (foldr (either . part . Logical) (part result) (Forall.logicals scheme))
      Quantified scheme -> foldr (either . part . Logical) (pure False) (Forall.logicals scheme)
      Type universe -> part universe
      Small representation -> part representation
      _ -> pure False
    either left right = do
      left <- left
      if left then pure True else right

-- |
-- What a type is known to be so far, if that is a function: the scheme of
-- its parameter, and what it gives. The parameter of a plain function is a
-- lazy type, and that of one given its argument evaluated, @!a -> b@, is a
-- strict one.
function :: Type s scope -> ST s (Maybe (ForallOver TypeF (Logical s scope) scope, Type s scope))
function typex = fmap (\(_, scheme, result) -> (scheme, result)) <$> functionParts typex

-- |
-- What a type is known to be so far, if that is a function: its
-- multiplicity, the scheme of its parameter, and what it gives, as
-- 'function' has them.
functionParts :: Type s scope -> ST s (Maybe (Type s scope, ForallOver TypeF (Logical s scope) scope, Type s scope))
functionParts typex =
  known typex >>= \case
    found | Just expanded <- stArrow found -> functionParts expanded
    Function multiplicity parameter result -> lazily multiplicity parameter result
    SchemeFunction multiplicity scheme result -> pure (Just (multiplicity, scheme, result))
    Call head result ->
      known head >>= \case
        Call head parameter ->
          known head >>= \case
            Constructor Type2.Arrow -> lazily (Constructor Type2.MultiplicityMany) parameter result
            _ -> pure Nothing
        _ -> pure Nothing
    _ -> pure Nothing
  where
    known = \case
      Logical logical ->
        solution logical >>= \case
          Just typex -> known typex
          Nothing -> pure (Logical logical)
      typex -> pure typex
    -- A parameter whose type is known to have a forall of its own has that
    -- scheme.
    lazily multiplicity parameter result =
      known parameter >>= \case
        Quantified scheme -> pure (Just (multiplicity, scheme, result))
        _ -> pure (Just (multiplicity, Forall.mono Levity.lazy parameter, result))

-- |
-- What a type is known to be so far, if that is a type with a @forall@ of
-- its own: its scheme.
quantified :: Type s scope -> ST s (Maybe (ForallOver TypeF (Logical s scope) scope))
quantified typex =
  settle typex >>= \case
    Quantified scheme -> pure (Just scheme)
    _ -> pure Nothing

-- |
-- Whether a type is an unknown that has not been worked out, and that
-- does not stand for itself alone.
unknown :: Type s scope -> ST s Bool
unknown typex =
  settle typex >>= \case
    Logical logical -> not <$> rigidly logical
    _ -> pure False
  where
    rigidly :: Logical s scope' -> ST s Bool
    rigidly = \case
      Box reference ->
        readSTRef reference >>= \case
          Skolem {} -> pure True
          _ -> pure False
      Shift logical -> rigidly logical

-- |
-- A type as far as it has been worked out at its head.
settle :: Type s scope -> ST s (Type s scope)
settle = \case
  Logical logical ->
    solution logical >>= \case
      Just typex -> settle typex
      Nothing -> pure (Logical logical)
  typex -> pure typex

-- |
-- An ST arrow, @a -[s]> b@, as the function it is, @a -> ST s b@.
stArrow :: Type s scope -> Maybe (Type s scope)
stArrow = \case
  Call (Call (Call (Constructor Type2.STArrow) parameter) region) result ->
    Just (Function (Constructor Type2.MultiplicityMany) parameter (Constructor Type2.ST `Call` region `Call` result))
  _ -> Nothing

-- |
-- What an unknown was found to be, if it has been.
solution :: Logical s scope -> ST s (Maybe (Type s scope))
solution = \case
  Box reference ->
    readSTRef reference >>= \case
      Solved typex -> pure (Just typex)
      Unsolved {} -> pure Nothing
      Skolem {} -> pure Nothing
  Shift logical -> fmap Type.Substitute.shift <$> solution logical

-- todo merge this with Semantic.Check.Go.Type checking somehow
typeCheck :: Context s scope -> Position -> Type s scope -> Type s scope -> ST s ()
typeCheck context_ position = typeCheckWith context_
  where
    typeCheckWith :: Context s scope -> Type s scope -> Type s scope -> ST s ()
    typeCheckWith context@Context {localEnvironment} = typeCheck
      where
        typeCheck kind = \case
          Logical (Box reference) ->
            readSTRef reference >>= \case
              Solved typex -> typeCheck kind typex
              Unsolved {kind = kind'} -> do
                unify context position kind kind'
              Skolem {kind = kind'} -> do
                unify context position kind kind'
          Logical (Shift logical) -> do
            kind <- unshift context position kind
            typeCheckWith (Shift0.unshift context) kind (Logical logical)
          Variable index -> case localEnvironment Local.Table.! index of
            Local.Rigid {rigid} -> do
              unify context position kind (Type.Substitute.logical rigid)
            Local.Wobbly {wobbly} -> do
              unify context position kind wobbly
          Constructor constructor -> do
            kind' <- Context.lookupKind position context constructor
            unify context position kind' kind
          Constraint -> unify context position (Type Large) kind
          Levity -> unify context position (Type Large) kind
          Multiplicity -> unify context position (Type Large) kind
          Representation -> unify context position (Type Large) kind
          Small representation -> do
            typeCheck Representation representation
            unify context position Universe kind
          Large -> unify context position Universe kind
          Universe -> error "type checking universe"
          Call functionx parameter -> do
            level <- fresh Universe
            parameterKind <- fresh (Type level)
            typeCheck (Function (Constructor Type2.MultiplicityMany) parameterKind kind) functionx
            typeCheck parameterKind parameter
          Function multiplicity argument result -> do
            level <- fresh Universe
            level' <- fresh Universe
            typeCheck Multiplicity multiplicity
            typeCheck (Type level) argument
            typeCheck (Type level') result
            arrow context position level level' kind
          -- The scheme was checked where it was written.
          SchemeFunction multiplicity _ result -> do
            unify context position Levity.typex kind
            typeCheck Multiplicity multiplicity
            keptAnyhow result
          -- So was this, which is held as a constructor holds a field of
          -- its scheme: boxed.
          Quantified _ -> unify context position Levity.typex kind
          Type universe -> do
            typeCheck Universe universe
            unify context position (Type Large) kind
        -- Whether a type is one of values, kept in whichever way.
        keptAnyhow typex = do
          representation <- fresh Representation
          typeCheck (Type (Small representation)) typex

-- |
-- Say what kind a function type has, given the universe of what the function
-- is given and that of what it gives. A function between types is a value
-- that is kept boxed, whatever it gives. What it is given is not evaluated
-- yet, so that is kept boxed too: something that has to be evaluated is
-- given with @!a -> b@. A function between kinds is a kind. Which of the two
-- this is may be known from any of the three.
arrow :: forall s scope. Context s scope -> Position -> Type s scope -> Type s scope -> Type s scope -> ST s ()
arrow context position argument result kind = do
  argument' <- shallow argument
  result' <- shallow result
  whole <-
    shallow kind >>= \case
      Type universe -> shallow universe
      kind -> pure kind
  let known = [argument', result', whole]
  if
    | any large known -> do
        unify context position Large result
        unify context position (Type Large) kind
    | any small known -> do
        case argument' of
          Small representation ->
            shallow representation >>= \case
              Logical _ -> unify context position Levity.boxed representation
              Constructor Type2.Boxed -> pure ()
              _ -> lazyUnboxed position
          _ -> unify context position (Small Levity.boxed) argument
        representation <- fresh Representation
        unify context position (Small representation) result
        unify context position Levity.typex kind
    | otherwise -> unify context position (Type result) kind
  where
    large, small :: Type s scope -> Bool
    large = \case
      Large -> True
      _ -> False
    small = \case
      Small _ -> True
      _ -> False

-- |
-- A type as far as its outside has been worked out.
shallow :: Type s scope -> ST s (Type s scope)
shallow = \case
  Logical logical ->
    solution logical >>= \case
      Just typex -> shallow typex
      Nothing -> pure (Logical logical)
  typex -> pure typex

-- |
-- How the values of a type are kept, as its kind says, which goes by what
-- the type is made with. What is not a type of values, such as a levity, is
-- not kept at all, and is taken to be boxed.
representation :: forall s scope. Context s scope -> Position -> Type s scope -> ST s (Type s scope)
representation context position = made (0 :: Int)
  where
    made :: Int -> Type s scope -> ST s (Type s scope)
    made count typex =
      shallow typex >>= \case
        Logical logical -> kindOf logical >>= given count
        Variable index -> case localEnvironment context Local.Table.! index of
          Local.Rigid {rigid} -> given count (Type.Substitute.logical rigid)
          Local.Wobbly {wobbly} -> given count wobbly
        Constructor constructor -> Context.lookupKind position context constructor >>= given count
        Call function _ -> made (count + 1) function
        _ -> pure Levity.boxed
    -- What a type of some kind is kept as, once it is given as many types as
    -- are said.
    given :: Int -> Type s scope -> ST s (Type s scope)
    given count kind =
      shallow kind >>= \case
        Function _ _ result | count > 0 -> given (count - 1) result
        Type universe ->
          shallow universe >>= \case
            Small representation -> pure representation
            Large -> pure Levity.boxed
            universe -> do
              representation <- fresh Representation
              unify context position (Small representation) universe
              pure representation
        kind@(Logical _) | count == 0 -> do
          representation <- fresh Representation
          unify context position (Type (Small representation)) kind
          pure representation
        _ -> pure Levity.boxed
    kindOf :: forall scope'. Logical s scope' -> ST s (Type s scope')
    kindOf = \case
      Box reference ->
        readSTRef reference >>= \case
          Unsolved {kind} -> pure kind
          Skolem {kind} -> pure kind
          Solved {} -> error "a type that is worked out has no kind of its own"
      Shift logical -> Type.Substitute.shift <$> kindOf logical

-- |
-- New unknowns, or new types that stand for themselves alone, for the
-- variables of a scheme. The kind of one may name another, as in
-- @forall (r :: Representation) (a :: TYPE r)@, so they are all made before
-- any is given its kind.
telescope ::
  (Type s scope -> Box s scope) ->
  Strict.Vector (TypeF (Logical s scope) (Local ':+ scope)) ->
  ST s (Strict.Vector (Type s scope))
telescope box parameters = do
  references <- traverse (const (newSTRef $! box Representation)) parameters
  let types = Logical . Box <$> references
  zipWithM_ (\reference kind -> writeSTRef reference $! box (instanced types kind)) (toList references) (toList parameters)
  pure types

-- |
-- Marking a type with `Known` forces a type to not be erased so that the
-- runtime can know what it is. `mark` only forces the head normal form of a
-- type to be known. So `mark (List a)` will only force `List` to be known, not
-- `a`.
--
-- This is done to allow type class variable to not be counted as runtime
-- variables in type class default methods.
mark :: forall s scope. Context s scope -> Position -> Mask.Erasure -> Type s scope -> ST s ()
mark context position erasure term_ = mark context term_
  where
    mark :: Context s scope' -> Type s scope' -> ST s ()
    mark context@Context {localEnvironment} = \case
      Logical (Box reference')
        | otherwise ->
            readSTRef reference' >>= \case
              Unsolved {kind, constraints, erasure = erasure'} -> do
                writeSTRef reference' Unsolved {kind, constraints, erasure = erasure <> erasure'}
              Solved typex -> mark context typex
              Skolem {} -> pure ()
      Logical (Shift logical) -> do
        mark (Shift0.unshift context) (Logical logical)
      Variable index -> case localEnvironment Local.Table.! index of
        Local.Rigid {mask}
          | Mask.valid mask erasure -> pure ()
          | otherwise -> mismask
        Local.Wobbly {} -> case erasure of
          Mask.Erased -> pure ()
          Mask.Known -> error "runtime mask on wobbly"
      Constructor _ -> pure ()
      Call term1 _ -> mark context term1
      Function {} -> pure ()
      SchemeFunction {} -> pure ()
      Quantified {} -> pure ()
      Type {} -> pure ()
      Constraint -> pure ()
      Small {} -> pure ()
      Large -> pure ()
      Universe -> pure ()
      Levity -> pure ()
      Multiplicity -> pure ()
      Representation -> pure ()
    mismask = abort position (Mismask context term_)

occurs ::
  Context s scope ->
  Position ->
  Mask.Erasure ->
  STRef s (Box s scope) ->
  Type s scope ->
  ST s ()
occurs context position erasure reference term_ = do
  occurs term_
  mark context position erasure term_
  where
    occurs = \case
      Logical (Box reference')
        | reference == reference' -> occurrenece
        | otherwise ->
            readSTRef reference' >>= \case
              Unsolved {} -> pure ()
              Solved typex -> occurs typex
              Skolem {} -> pure ()
      Logical Shift {} -> pure ()
      Variable _ -> pure ()
      Constructor _ -> pure ()
      Call term1 term2 -> do
        occurs term1
        occurs term2
      Function multiplicity argument result -> do
        occurs multiplicity
        occurs argument
        occurs result
      SchemeFunction multiplicity scheme result -> do
        occurs multiplicity
        traverse_ (occurs . Logical) (Forall.logicals scheme)
        occurs result
      Quantified scheme -> traverse_ (occurs . Logical) (Forall.logicals scheme)
      Type universe -> do
        occurs universe
      Constraint -> pure ()
      Small representation -> occurs representation
      Large -> pure ()
      Universe -> pure ()
      Multiplicity -> pure ()
      Levity -> pure ()
      Representation -> pure ()
    occurrenece = abort position (Occurs context reference term_)

-- |
-- An unknown is worked out to be a type: what was asked of the unknown is
-- asked of the type. The unknown is written as the type first, so that a
-- class asked of a region that it is part of is asked of the region with it
-- worked out.
reconstrain ::
  Context s scope ->
  Position ->
  STRef s (Box s scope) ->
  Map (Type2.Index scope) [Delay s scope] ->
  Type s scope ->
  ST s ()
reconstrain context position reference constraints term = do
  writeSTRef reference $! Solved term
  for_ (Map.toList constraints) $ \(classx, delays) ->
    for_ delays $ \Delay {arguments, evidence, ofRegion} -> do
      evidence' <- case ofRegion of
        Nothing -> constrainWith context position classx term arguments
        Just region -> constrainWith context position classx region []
      Evidence.unify context position evidence evidence'

-- |
-- The first of some things that passes a test.
firstM :: (Monad m) => (a -> m Bool) -> [a] -> m (Maybe a)
firstM test = \case
  [] -> pure Nothing
  first : rest -> do
    passed <- test first
    if passed then pure (Just first) else firstM test rest

-- |
-- Whether two lists of types are the same as they stand: nothing is made
-- to be anything. Types that are not worked out yet are the same only if
-- they are the same unknown.
sameAll :: [Type s scope] -> [Type s scope] -> ST s Bool
sameAll = comparedAll False

-- |
-- Whether two lists of types could be the same: a type that is not worked
-- out yet could be anything.
alikeAll :: [Type s scope] -> [Type s scope] -> ST s Bool
alikeAll = comparedAll True

-- |
-- Whether two types could be the same, with nothing made to be anything.
alike :: Type s scope -> Type s scope -> ST s Bool
alike = compared True

-- |
-- Whether two types are already known to be the same, with nothing made to
-- be anything.
identical :: Type s scope -> Type s scope -> ST s Bool
identical = compared False

comparedAll :: Bool -> [Type s scope] -> [Type s scope] -> ST s Bool
comparedAll open left right
  | length left /= length right = pure False
  | otherwise = and <$> zipWithM (compared open) left right

compared :: forall s scope. Bool -> Type s scope -> Type s scope -> ST s Bool
compared open = go
  where
    go :: forall scope'. Type s scope' -> Type s scope' -> ST s Bool
    go left right = case (left, right) of
      (Logical (Box reference), _) ->
        readSTRef reference >>= \case
          Solved left -> go left right
          Unsolved {} -> unknown reference right
          Skolem {} -> itself reference right
      (_, Logical (Box reference)) ->
        readSTRef reference >>= \case
          Solved right -> go left right
          Unsolved {} -> pure open
          Skolem {} -> case left of
            Logical _ -> pure open
            _ -> pure False
      (Logical (Shift left), Logical (Shift right)) -> go (Logical left) (Logical right)
      -- One is from a scope further out and the other is not: if it is
      -- worked out, it is looked at as it is here.
      (Logical (Shift logical), _) ->
        known logical >>= \case
          Just left -> go (Type.Substitute.shift left) right
          Nothing -> pure open
      (_, Logical (Shift logical)) ->
        known logical >>= \case
          Just right -> go left (Type.Substitute.shift right)
          Nothing -> pure open
      (Variable left, Variable right) -> pure (left == right)
      (Constructor left, Constructor right) -> pure (left == right)
      (Call function argument, Call function' argument') -> both (go function function') (go argument argument')
      (Function multiplicity argument result, Function multiplicity' argument' result') ->
        both (go multiplicity multiplicity') (both (go argument argument') (go result result'))
      (Type left, Type right) -> go left right
      (Constraint, Constraint) -> pure True
      (Small left, Small right) -> go left right
      (Large, Large) -> pure True
      (Universe, Universe) -> pure True
      (Levity, Levity) -> pure True
      (Multiplicity, Multiplicity) -> pure True
      (Representation, Representation) -> pure True
      _ -> pure False
    both left right = do
      left <- left
      if left then right else pure False
    -- What an unknown is, if it has been worked out.
    known :: forall scope'. Logical s scope' -> ST s (Maybe (Type s scope'))
    known = \case
      Box reference ->
        readSTRef reference >>= \case
          Solved typex -> pure (Just typex)
          Unsolved {} -> pure Nothing
          Skolem {} -> pure Nothing
      Shift logical -> fmap Type.Substitute.shift <$> known logical
    -- An unknown on the left: the same as itself, and otherwise only what
    -- an unknown could be.
    unknown :: forall scope'. STRef s (Box s scope') -> Type s scope' -> ST s Bool
    unknown reference = \case
      Logical (Box reference')
        | reference == reference' -> pure True
        | otherwise ->
            readSTRef reference' >>= \case
              Solved right -> unknown reference right
              Unsolved {} -> pure open
              Skolem {} -> pure open
      _ -> pure open
    -- A type that stands for itself alone on the left: the same as itself,
    -- and otherwise only what an unknown could be.
    itself :: forall scope'. STRef s (Box s scope') -> Type s scope' -> ST s Bool
    itself reference = \case
      Logical (Box reference')
        | reference == reference' -> pure True
        | otherwise ->
            readSTRef reference' >>= \case
              Solved right -> itself reference right
              Unsolved {} -> pure open
              Skolem {} -> pure False
      Logical (Shift _) -> pure open
      _ -> pure False

unshiftBox ::
  Context s (scope1 ':+ scopes) ->
  Position ->
  ST s Void ->
  (Type s (scope1 ':+ scopes) -> ST s (Type s scopes)) ->
  STRef s (Box s (scope2 ':+ scopes)) ->
  TypeF (Logical s (scope1 ':+ scopes)) (scope1 ':+ scopes) ->
  Map (Type2.Index (scope3 ':+ scopes)) [Delay s (scope1 ':+ scopes)] ->
  Mask.Erasure ->
  ST s (Logical s scopes)
unshiftBox context position misshift unshift reference kind constraints erasure = do
  let unshiftDelay (key, delays) = do
        key <- Type2.partialUnshift misshift key
        delays <- for delays $ \Delay {arguments, evidence, ofRegion} -> do
          arguments <- traverse unshift arguments
          evidence <- Evidence.unshift context position evidence
          ofRegion <- traverse unshift ofRegion
          pure Delay {arguments, evidence, ofRegion}
        pure (key, delays)
  kind <- unshift kind
  -- Type variables may link to constraints that mention the variable
  -- itself. To allow unshifting these cycles, the unshifted box is
  -- initialized with undefined then later let to it's proper value.
  box <- newSTRef $ error "unshift cycle"
  writeSTRef reference $! Solved $ Logical $ Shift $ Box box
  -- there's no Map.traverseKeysMonotonic
  constraints <- Map.fromAscList <$> traverse unshiftDelay (Map.toAscList constraints)
  writeSTRef box $! Unsolved {kind, constraints, erasure}
  pure $ Box box

unshift ::
  forall s scope scopes.
  Context s (scope ':+ scopes) ->
  Position ->
  Type s (scope ':+ scopes) ->
  ST s (Type s scopes)
unshift context position typex = unshift typex
  where
    unshift = \case
      Logical (Box reference) ->
        readSTRef reference >>= \case
          Unsolved {kind, constraints, erasure} -> do
            box <- unshiftBox context position misshift unshift reference kind constraints erasure
            pure $ Logical box
          Solved term -> unshift term
          -- It is of this scope, and cannot be said further out.
          Skolem {} -> abort position $ Unshift context typex
      Logical (Shift logical) -> pure (Logical logical)
      Variable index -> Variable <$> Local.partialUnshift misshift index
      Constructor index -> Constructor <$> Type2.partialUnshift misshift index
      Call term1 term2 -> do
        term1 <- unshift term1
        term2 <- unshift term2
        pure (Call term1 term2)
      Function multiplicity argument result -> do
        multiplicity <- unshift multiplicity
        argument <- unshift argument
        result <- unshift result
        pure (Function multiplicity argument result)
      SchemeFunction multiplicity scheme result -> do
        multiplicity <- unshift multiplicity
        scheme <- movedScheme (Shift.Unshift escaped) Shift.Id scheme
        result <- unshift result
        pure (SchemeFunction multiplicity scheme result)
      Quantified scheme -> Quantified <$> movedScheme (Shift.Unshift escaped) Shift.Id scheme
      Type universe -> do
        universe <- unshift universe
        pure (Type universe)
      Constraint -> pure Constraint
      Small representation -> do
        representation <- unshift representation
        pure (Small representation)
      Large -> pure Large
      Universe -> pure Universe
      Levity -> pure Levity
      Multiplicity -> pure Multiplicity
      Representation -> pure Representation
    misshift = do
      abort position $ Unshift context typex
    escaped = error "a type variable of a scope that is left, in a scheme"
    -- A scheme is moved out a part at a time. What is under its variables is
    -- moved under them: the indexes in it are moved as the category for
    -- them says, and what an unknown in it is moved out to is put there by
    -- the second.
    movedScheme ::
      Shift.Category inner outer ->
      Shift.Category scopes outer ->
      ForallOver TypeF (Logical s (scope ':+ scopes)) inner ->
      ST s (ForallOver TypeF (Logical s scopes) outer)
    movedScheme indexes placed ForallOver {parameters, constraints, equations, result} = do
      parameters <- traverse (movedType (Shift.Over indexes) (Shift.Shift Shift.:. placed)) parameters
      constraints <- case constraints of
        Value {levity} -> do
          levity <- movedType indexes placed levity
          pure Value {levity}
        Constraints required given -> do
          required <- for required $ \Required.Constraint {classx, head, arguments} -> do
            arguments <- traverse (movedType (Shift.Over indexes) (Shift.Shift Shift.:. placed)) arguments
            pure Required.Constraint {classx = Shift.map indexes classx, head, arguments}
          given <- for given $ \Parameter {name, scheme} -> do
            scheme <- movedScheme (Shift.Over indexes) (Shift.Shift Shift.:. placed) scheme
            pure Parameter {name, scheme}
          pure (Constraints required given)
      equations <- for equations $ \(left, right) -> do
        left <- movedType (Shift.Over indexes) (Shift.Shift Shift.:. placed) left
        right <- movedType (Shift.Over indexes) (Shift.Shift Shift.:. placed) right
        pure (left, right)
      result <- movedType (Shift.Over indexes) (Shift.Shift Shift.:. placed) result
      pure ForallOver {parameters, constraints, equations, result}
    movedType ::
      Shift.Category inner outer ->
      Shift.Category scopes outer ->
      TypeF (Logical s (scope ':+ scopes)) inner ->
      ST s (TypeF (Logical s scopes) outer)
    movedType indexes placed = \case
      Logical logical -> Shift.map placed <$> unshift (Logical logical)
      Variable index -> pure (Variable (Shift.map indexes index))
      Constructor index -> pure (Constructor (Shift.map indexes index))
      Call term1 term2 -> Call <$> movedType indexes placed term1 <*> movedType indexes placed term2
      Function multiplicity argument result ->
        Function <$> movedType indexes placed multiplicity <*> movedType indexes placed argument <*> movedType indexes placed result
      SchemeFunction multiplicity scheme result ->
        SchemeFunction <$> movedType indexes placed multiplicity <*> movedScheme indexes placed scheme <*> movedType indexes placed result
      Quantified scheme -> Quantified <$> movedScheme indexes placed scheme
      Type universe -> Type <$> movedType indexes placed universe
      Constraint -> pure Constraint
      Small representation -> Small <$> movedType indexes placed representation
      Large -> pure Large
      Universe -> pure Universe
      Levity -> pure Levity
      Multiplicity -> pure Multiplicity
      Representation -> pure Representation

-- |
-- What a type that nothing is asked of, and that was never worked out, is
-- taken to be: any type of its kind will do, as nothing can tell which.
defaultFrom,
  defaultUniverse ::
    Position ->
    Type s scope' ->
    ST s (Simple.Type scope)
defaultFrom position kind = case kind of
  Logical (Shift logical) -> defaultFrom position (Logical logical)
  Logical (Box reference) ->
    readSTRef reference >>= \case
      Solved kind -> defaultFrom position kind
      Unsolved {} -> unsupportedFeatureConstraintedTypeDefaulting position
      Skolem {} -> unsupportedFeatureConstraintedTypeDefaulting position
  Type universe -> defaultUniverse position universe
  Levity -> pure $ Constructor Type2.Lazy
  -- A multiplicity that nothing says anything of may be either, and is
  -- taken to be @Many@, the multiplicity of a plain function. Boolean
  -- unification leaves only such unknowns open, whatever they turn out to
  -- be.
  Multiplicity -> pure $ Constructor Type2.MultiplicityMany
  -- What nothing says is kept in another way is kept boxed. That is all that
  -- is ever worked out of a representation: one that varies is written.
  Representation -> pure Levity.boxed
  Universe -> pure (Small Levity.boxed)
  -- A variable of another kind, such as a promoted one, that nothing asks
  -- anything of: what a definition is given at a type that is used nowhere.
  -- Nothing is done with types once they are checked, so any type will do.
  _ -> pure $ Constructor (Type2.Tuple 0)
defaultUniverse position universe = case universe of
  Logical (Shift logical) -> defaultUniverse position (Logical logical)
  Logical (Box reference) ->
    readSTRef reference >>= \case
      Solved kind -> defaultUniverse position kind
      Unsolved {} -> pure Levity.typex
      Skolem {} -> unsupportedFeatureConstraintedTypeDefaulting position
  -- Nothing is done with types once they are checked, however their values
  -- are kept, so any type will do.
  Small _ -> pure $ Constructor (Type2.Tuple 0)
  Large -> pure Levity.typex
  _ -> error "unexpected universe kind"

-- |
-- Where a type variable that was moved out of a scope was moved to, if it
-- was: the type evidence that is moved with it is for. A region that a class
-- waits on is moved with what is in it, if all of that was moved.
moved :: Type s (scope ':+ scopes) -> ST s (Maybe (Type s scopes))
moved = \case
  Logical (Box reference) ->
    readSTRef reference >>= \case
      Solved typex -> moved typex
      _ -> pure Nothing
  Logical (Shift logical) -> pure $ Just (Logical logical)
  Constructor index -> pure (Constructor <$> Type2.partialUnshift Nothing index)
  Variable index -> pure (Variable <$> Local.partialUnshift Nothing index)
  Call function argument -> do
    function <- moved function
    argument <- moved argument
    pure (Call <$> function <*> argument)
  _ -> pure Nothing
