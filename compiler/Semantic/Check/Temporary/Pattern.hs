{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- Patterns, checked against the type of what they match into a tree of
-- their own that is solved afterwards. Matching on a constructor may tell
-- what type variables are, hide types, and give evidence for what the
-- constructor requires; all of that is known inside the match, through the
-- context a pattern's variables are bound in.
module Semantic.Check.Temporary.Pattern where

import qualified Semantic.Check.Binding.Linear as Linearity
import Control.Monad (foldM, unless, when, zipWithM)
import Control.Monad.ST (ST)
import Data.STRef (modifySTRef)
import qualified Core.Builtin as Builtin
import qualified Core.Tree.Class as Class (Class (..))
import qualified Core.Tree.Constraint as Constraint (ConstraintF (..))
import qualified Core.Tree.Evidence as Evidence (EvidenceF (..))
import qualified Core.Tree.Forall as Core (mono)
import Core.Tree.Forall (ForallOver (..))
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.Instanciation (InstanciationF ((::<>)), StrategyF (Mono, levity))
import qualified Core.Tree.Forall as Forall (simplify)
import Semantic.Check.Scheme (instanciate)
import qualified Semantic.Check.TypeAnnotation as Annotation
import qualified Core.Tree.Type as Core (Type, TypeF (Constructor, Quantified), char, constructor, list, typex)
import Core.Tree.TypeDeclaration (assumeClass, assumeData)
import qualified Core.Tree.Type as Type (lazy, strict)
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (for_, toList, traverse_)
import Data.Map (Map)
import qualified Data.Map as Map (empty)
import qualified Data.Strict.Vector1 as Strict (Vector1)
import qualified Data.Strict.Vector1 as Strict.Vector1 (fromList')
import qualified Data.Vector.Strict as Strict (Vector)
import Data.Traversable (for)
import qualified Data.Vector.Strict as Strict.Vector
import Error
  ( derivingMade,
    lazyUnboxed,
    mismatchedConstructorArguments,
    refiningBinding,
  )
import qualified Semantic.Check.Instanciate.Constructor as ConstructorInstance
import Semantic.Check.Context (Context (..), shiftDefaulting)
import qualified Semantic.Check.Warning as Warning
import Semantic.Check.Instanciate.Data (DataInstance (DataInstance))
import qualified Semantic.Check.Instanciate.Data as DataInstance
import Semantic.Check.Instanciate.Entry (EntryInstance (..))
import qualified Semantic.Check.Instanciate.Entry as EntryInstance (given, multiplicity, takenWith)
import qualified Semantic.Check.Anonymous as Anonymous
import Semantic.Unify.Type (instanced)
import qualified Semantic.Check.Simple.Data as Simple.Data
import Core.Representation (Representation (Boxed))
import qualified Core.Representation as Representation (strictly)
import qualified Semantic.Check.Representation as Representation (known)
import Semantic.Check.Mask (Erasure (Known))
import Semantic.Check.Temporary.ConstructorInfo (ConstructorInfo)
import qualified Semantic.Check.Temporary.ConstructorInfo as ConstructorInfo
import Semantic.Check.Binding.Term (TermBinding (TermBinding), Type (..))
import qualified Semantic.Check.Binding.Term as TermBinding
import qualified Semantic.Shift0 as Shift0
import Semantic.Check.Binding.Linear (Counted (..))
import qualified Semantic.Check.Binding.Type as TypeBinding
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Table.Local as Local
import qualified Semantic.Index.Table.Term as Term
import qualified Semantic.Index.Table.Type as Type (Table (..), (!))
import Semantic.Index.Term (Bound)
import qualified Semantic.Index.Term as Bound (Bound (..))
import qualified Semantic.Index.Term as Index (Index (Pattern))
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope
import Semantic.Shift (shift)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import Semantic.Tree.Pattern (Failable (Unused))
import qualified Semantic.Tree.Pattern as Semantic
import qualified Semantic.Tree.Pattern as Solved
import Semantic.Check.Binding.Local (Equality (Given), shiftEquality)
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)
import Syntax.StringLiteral (StringLiteral)
import Syntax.Variable (Variable)
import Prelude hiding (Bool (False, True))
import qualified Prelude

data Pattern s scope
  = Wildcard
      { startPosition :: !Position,
        names :: !(Map Variable Position),
        levity :: !(Unify.Type s scope),
        typex :: !(Unify.Type s scope),
        -- | Whether what it is matched against is evaluated first: a bang
        -- pattern.
        forced :: !Prelude.Bool,
        -- | How the uses of its name are counted, if it is linear.
        counted :: !(Maybe (Counted s scope)),
        -- | How it is kept.
        representation :: !(Unify.Solve s Representation)
      }
  | -- | A name for something a constructor holds whose type has a @forall@
    -- of its own. Nothing else can be matched against such a thing.
    Polymorphic
      { position :: !Position,
        scheme :: !(Unify.Forall s scope),
        names :: !(Map Variable Position),
        counted :: !(Maybe (Counted s scope))
      }
  | -- | What an anonymous newtype that hides types holds, matched: the
    -- pattern for it, matched with those types standing for themselves
    -- alone, as a constructor's hidden types are.
    Opened
      { position :: !Position,
        opening :: ![Unify.Type s scope],
        inner :: !(Pattern s scope)
      }
  | Match
      { startPosition :: !Position,
        names :: !(Map Variable Position),
        levity :: !(Unify.Type s scope),
        typex :: !(Unify.Type s scope),
        irrefutable :: !Prelude.Bool,
        match :: !(Bindings s scope),
        -- | How what is matched is taken before it is matched, where it is
        -- something a constructor holds whose scheme requires something:
        -- at which types, and with what evidence.
        taken :: !(Maybe (Unify.Instanciation s scope)),
        representation :: !(Unify.Solve s Representation)
      }

data Bindings s scope
  = Constructor
      { -- | What matching on the constructor tells of the type variables
        -- of the type that is matched on.
        equalities :: ![Equality s scope],
        -- | The types the constructor hides.
        hidden :: ![Unify.Type s scope],
        -- | What is known to hold of types where the match is made: what
        -- the constructor requires of its types.
        required :: ![Required s scope],
        -- | How many things the constructor holds evidence for.
        evident :: !Int,
        constructorPosition :: !Position,
        constructor :: !(Constructor.Index scope),
        patterns :: !(Strict.Vector (Pattern s scope)),
        constructorInfo :: !(ConstructorInfo s scope),
        -- | The multiplicity of each thing the constructor holds.
        multiplicities :: !(Strict.Vector (Unify.Type s scope))
      }
  | Record
      { -- | What matching on the constructor tells of the type variables
        -- of the type that is matched on.
        equalities :: ![Equality s scope],
        -- | The types the constructor hides.
        hidden :: ![Unify.Type s scope],
        -- | What is known to hold of types where the match is made: what
        -- the constructor requires of its types.
        required :: ![Required s scope],
        -- | How many things the constructor holds evidence for.
        evident :: !Int,
        constructorPosition :: !Position,
        constructor :: !(Constructor.Index scope),
        -- | How many things the constructor holds, apart from evidence.
        arity :: !Int,
        fields :: !(Strict.Vector (Field s scope)),
        constructorInfo :: !(ConstructorInfo s scope),
        -- | The multiplicity of each thing the constructor holds.
        multiplicities :: !(Strict.Vector (Unify.Type s scope))
      }
  | -- | A number. The evidence it is compared with is in the scope of the
    -- whole pattern, where what the constructors before it hold is named.
    Integer
      { integer :: !Integer,
        unboxed :: !Prelude.Bool,
        evidence :: !(Unify.Evidence s (Scope.Pattern ':+ scope)),
        equal :: !(Unify.Evidence s (Scope.Pattern ':+ scope))
      }
  | Float
      { float :: !Rational,
        unboxed :: !Prelude.Bool,
        evidence :: !(Unify.Evidence s (Scope.Pattern ':+ scope)),
        equal :: !(Unify.Evidence s (Scope.Pattern ':+ scope))
      }
  | Character
      { character :: !Char
      }
  | String
      { string :: !StringLiteral
      }
  | List
      { items :: !(Strict.Vector1 (Pattern s scope))
      }

-- |
-- Something that holds of a type inside a match on a constructor that
-- requires it. The value that is matched holds the evidence: this says
-- which of the things it holds evidence for, counted from the first, and
-- then which class that one's class requires in turn, and so on, if it is
-- not that one itself.
data Required s scope = Required
  { classx :: !(Type2.Index scope),
    subject :: !(Unify.Type s scope),
    slot :: !Int,
    supers :: ![Int]
  }

-- |
-- Everything that holds when some things are required: each of them, and
-- whatever the class of each requires of the same type.
requirements :: Context s scope -> [(Type2.Index scope, Unify.Type s scope)] -> ST s [Required s scope]
requirements Context {typeEnvironment} asked = concat <$> zipWithM top [0 ..] asked
  where
    top slot (classx, subject) = entailed slot [] classx subject
    entailed slot supers classx subject = do
      Class.Class {constraints} <- do
        let get index = assumeClass <$> TypeBinding.content (typeEnvironment Type.! index)
        Builtin.index pure get classx
      children <- for (zip [0 ..] $ toList constraints) $ \(index, Constraint.Constraint {classx = super, arguments}) ->
        if null arguments
          then entailed slot (supers ++ [index]) super subject
          else pure []
      pure (Required {classx, subject, slot, supers} : concat children)

-- |
-- What holds inside a match on a pattern, with the evidence named as the
-- match names it: after what the pattern says its constructor holds comes
-- the evidence the constructor holds.
given :: (Bound -> Bound) -> Pattern s scope -> [Equality s (Scope.Pattern ':+ scope)]
given path = \case
  Wildcard {} -> []
  Polymorphic {} -> []
  Opened {inner} -> given path inner
  Match {match} -> case match of
    Constructor {required, patterns} ->
      holding path (length patterns) required
        ++ concat (zipWith (\index -> given (path . Bound.Select index)) [0 ..] (toList patterns))
    Record {required, fields} ->
      holding path (length fields) required
        ++ concat (zipWith (\index Field {field} -> given (path . Bound.Select index) field) [0 ..] (toList fields))
    List {items} -> concat (zipWith (\index -> given (path . Bound.Select index)) [0 ..] (toList items))
    Integer {} -> []
    Float {} -> []
    Character {} -> []
    String {} -> []

-- |
-- What holds where a constructor's match is, with the evidence named as
-- the match names it: the pattern at the place given holds the evidence
-- after the things it says, of which there are as many as given.
holding :: (Bound -> Bound) -> Int -> [Required s scope] -> [Equality s (Scope.Pattern ':+ scope)]
holding path base required = do
  Required {classx, subject, slot, supers} <- required
  let held = Evidence.Held {term = Index.Pattern (path (Bound.Select (base + slot) Bound.At))}
      super base index = Evidence.Super {base, index}
  pure (Given (shift classx) (Type.Substitute.shift subject) (foldl super held supers))

-- |
-- Where a pattern is checked inside the whole pattern it is part of: the
-- way to it from the top, and what holds there of what the constructors
-- around it and before it hold, named as the whole pattern names it. A
-- number matched there may use that.
data Place s scope = Place
  { path :: Bound -> Bound,
    known :: ![Equality s (Scope.Pattern ':+ scope)]
  }

-- |
-- The place of a pattern that is not part of another.
top :: Place s scope
top = Place {path = id, known = []}

-- |
-- The place of the pattern for something a constructor holds, given what
-- is known there.
under :: Int -> [Equality s (Scope.Pattern ':+ scope)] -> Place s scope -> Place s scope
under index known Place {path} = Place {path = path . Bound.Select index, known}

-- |
-- The context of the whole pattern as it is where a pattern inside it is
-- checked, for the evidence a number matched there is compared with. Only
-- what holds of types is read from it: nothing the pattern names may be
-- looked up yet, since the pattern is not all checked.
inside :: Place s scope -> Context s scope -> Context s (Scope.Pattern ':+ scope)
inside Place {known} Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity} =
  Context
    { termEnvironment = Term.Pattern unchecked termEnvironment,
      localEnvironment = Local.Pattern localEnvironment,
      typeEnvironment = Type.Pattern typeEnvironment,
      equalities = fmap shiftEquality equalities ++ known,
      defaulting = shiftDefaulting defaulting,
      generalising,
      warnings,
      settling,
      linearity = Linearity.shift linearity
    }
  where
    unchecked =
      Term.Bound
        { at = TermBinding {typex = pure (error "a name of a pattern looked up before it is checked"), counted = Nothing},
          select = Strict.Vector.empty
        }

data Field s scope = Field
  { index :: !Int,
    field :: !(Pattern s scope)
  }

(!) :: Pattern s scope -> Bound -> (Unify.Type s scope, Unify.Type s scope)
patternx@Polymorphic {scheme} ! _ = (levityOf patternx, Core.Quantified scheme)
Opened {inner} ! bound = inner ! bound
patternx ! Bound.At = (levityOf patternx, typex patternx)
patternx ! Bound.Select index bound = case patternx of
  Wildcard {} -> error "bad index"
  Match {match} -> case match of
    Constructor {patterns} -> patterns Strict.Vector.! index ! bound
    Record {fields} -> fields Strict.Vector.! index !! bound
      where
        Field {field} !! bound = field ! bound
    List {items} -> items Strict.Vector.! index ! bound
    Integer {} -> error "bad index"
    Float {} -> error "bad index"
    Character {} -> error "bad index"
    String {} -> error "bad index"

-- |
-- What a pattern names at a place, as a definition that is a pattern binds
-- it: its levity and its type, and, where it was bound to what a
-- constructor holds with a @forall@ of its own, how that is taken: at types
-- yet to be found, and with the evidence for what it requires, if it
-- requires something. What requires something is a function of the
-- evidence for it, which is a value.
taking ::
  Context s scope ->
  Position ->
  Pattern s scope ->
  Bound ->
  ST s (Unify.Type s scope, Unify.Type s scope, Maybe (Unify.Instanciation s scope))
taking context position patternx bound = case located patternx bound of
  Polymorphic {scheme} -> do
    (typex, instanciation) <- Unify.instanciate context position scheme
    pure $ case instanciation of
      _ ::<> Mono {levity} -> (levity, typex, Nothing)
      _ -> (Type.strict, typex, Just instanciation)
  _ -> let (levity, typex) = patternx ! bound in pure (levity, typex, Nothing)
  where
    located patternx bound = case (patternx, bound) of
      (Opened {inner}, _) -> located inner bound
      (_, Bound.At) -> patternx
      (_, Bound.Select index bound) -> selected patternx index bound
    selected patternx index bound = case patternx of
      Match {match = Constructor {patterns}} -> located (patterns Strict.Vector.! index) bound
      Match {match = Record {fields}} | Field {field} <- fields Strict.Vector.! index -> located field bound
      Match {match = List {items}} -> located (items Strict.Vector.! index) bound
      _ -> error "bad index"

-- |
-- A pattern with more names for what it matches.
named :: Map Variable Position -> Pattern s scope -> Pattern s scope
named outer = \case
  Opened {position, opening, inner} -> Opened {position, opening, inner = named outer inner}
  patternx@Wildcard {names} -> patternx {names = outer <> names}
  patternx@Polymorphic {names} -> patternx {names = outer <> names}
  patternx@Match {names} -> patternx {names = outer <> names}

-- |
-- The levity of what a pattern is matched against.
levityOf :: Pattern s scope -> Unify.Type s scope
levityOf = \case
  Wildcard {levity} -> levity
  Match {levity} -> levity
  -- What has a scheme of its own is held at the levity its scheme says,
  -- and strictly if it requires something, as a function of the evidence.
  Polymorphic {scheme = ForallOver {constraints}} -> case constraints of
    Value {levity} -> levity
    Constraints {} -> Type.strict
  Opened {inner} -> levityOf inner

augment :: Pattern s scope -> Context s scope -> Context s (Scope.Pattern ':+ scope)
augment patternx Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity} =
  Context
    { termEnvironment = Term.Pattern (augmentPattern Prelude.False patternx) termEnvironment,
      localEnvironment = Local.Pattern localEnvironment,
      typeEnvironment = Type.Pattern typeEnvironment,
      equalities = fmap shiftEquality (learnt patternx ++ equalities) ++ given id patternx,
      defaulting = shiftDefaulting defaulting,
      generalising,
      warnings,
      settling,
      linearity = Linearity.shift linearity {Linearity.active = [use | Counted {use} <- counters patternx] ++ Linearity.active linearity}
    }

-- |
-- The names of a pattern that are counted.
counters :: Pattern s scope -> [Counted s scope]
counters = \case
  Wildcard {counted} -> toList counted
  Polymorphic {counted} -> toList counted
  Opened {inner} -> counters inner
  Match {match} -> case match of
    Constructor {patterns} -> foldMap counters patterns
    Record {fields} -> foldMap (\Field {field} -> counters field) fields
    List {items} -> foldMap counters items
    Integer {} -> []
    Float {} -> []
    Character {} -> []
    String {} -> []

-- |
-- Everything that matching a pattern tells of type variables, from the
-- pattern and from the patterns inside it.
learnt :: Pattern s scope -> [Equality s scope]
learnt = \case
  Wildcard {} -> []
  Polymorphic {} -> []
  Opened {inner} -> learnt inner
  Match {match} -> case match of
    Constructor {equalities, patterns} -> foldMap learnt patterns ++ equalities
    Record {equalities, fields} -> foldMap (\Field {field} -> learnt field) fields ++ equalities
    List {items} -> foldMap learnt items
    Integer {} -> []
    Float {} -> []
    Character {} -> []
    String {} -> []

-- |
-- What a pattern binds, for the checker. What a lazy pattern binds is lazy,
-- and so is what the patterns inside it bind, whatever the constructor
-- holds strictly: nothing is matched until one of them is wanted.
augmentPattern :: Prelude.Bool -> Pattern s scopes -> Term.Bound (TermBinding s) (scope ':+ scopes)
augmentPattern lazy Opened {inner} = augmentPattern lazy inner
augmentPattern lazy patternx = Term.Bound {at, select}
  where
    visible
      | lazy = Type.lazy
      | otherwise = levityOf patternx
    at =
      TermBinding
        { typex = pure $ Wobbly $ case patternx of
            Polymorphic {scheme} -> Type.Substitute.shift scheme
            Opened {} -> error "opened before"
            _ -> Type.Substitute.shift (Core.mono visible $ typex patternx),
          counted = case patternx of
            Wildcard {counted} -> Shift0.shift <$> counted
            Polymorphic {counted} -> Shift0.shift <$> counted
            _ -> Nothing
        }
    select = case patternx of
      Wildcard {} -> Strict.Vector.empty
      Polymorphic {} -> Strict.Vector.empty
      Opened {} -> error "opened before"
      Match {match, irrefutable}
        | lazy <- lazy || irrefutable -> case match of
            List {items} -> Strict.Vector.map (augmentPattern lazy) items
            Constructor {patterns} -> fmap (augmentPattern lazy) patterns
            Record {fields} -> fmap augmentField fields
              where
                augmentField Field {field} = augmentPattern lazy field
            Integer {} -> Strict.Vector.empty
            Float {} -> Strict.Vector.empty
            Character {} -> Strict.Vector.empty
            String {} -> Strict.Vector.empty

-- |
-- The types that the constructors of a pattern hide, each with where its
-- constructor is.
owned :: Pattern s scope -> [(Position, Unify.Type s scope)]
owned = \case
  Wildcard {} -> []
  Polymorphic {} -> []
  Opened {position, opening, inner} -> [(position, typex) | typex <- opening] ++ owned inner
  Match {match} -> case match of
    Constructor {constructorPosition, hidden, patterns} ->
      [(constructorPosition, typex) | typex <- hidden] ++ foldMap owned patterns
    Record {constructorPosition, hidden, fields} ->
      [(constructorPosition, typex) | typex <- hidden] ++ foldMap (\Field {field} -> owned field) fields
    List {items} -> foldMap owned items
    Integer {} -> []
    Float {} -> []
    Character {} -> []
    String {} -> []

-- |
-- Check that what a pattern's constructors hide is no part of some types.
-- These are the types that are seen from outside what the pattern is
-- matched for: the type of what is matched, and the type of what is made
-- of it.
sealed :: Context s scope -> Pattern s scope -> [Unify.Type s scope] -> ST s ()
sealed context patternx types = case owned patternx of
  [] -> pure ()
  own@((position, _) : _) -> traverse_ (Unify.sealed context position (snd <$> own)) types

-- |
-- Check that a pattern may be matched late, as the pattern of a binding is:
-- only when one of its variables is asked for. That cannot be for a pattern
-- that hides a type or tells something of one, because what is hidden or
-- told would have to be known wherever the variables are.
bindable :: Position -> Pattern s scope -> ST s ()
bindable position patternx = case (owned patternx, learnt patternx) of
  ([], []) -> pure ()
  _ -> refiningBinding position

-- |
-- Set the type of what is matched against the type a constructor makes.
-- For a constructor that says what type it makes, this may tell something
-- of the type's variables. For any other the two are simply the same.
--
-- It also says whether the constructor could have made what is matched: a
-- constructor that makes the type at something that cannot be what is
-- matched never has, and its branch is never reached.
matched ::
  Context s scope ->
  Position ->
  DataInstance s scope ->
  Type2.Index scope ->
  ConstructorInstance.ConstructorInstance s scope ->
  Unify.Type s scope ->
  ST s ([Equality s scope], Prelude.Bool)
matched context position datax typeIndex instancex typex
  | ConstructorInstance.indexed instancex = do
      -- It is a value of the type to begin with, given something.
      Unify.unify context position typex (DataInstance.baseType datax typeIndex)
      let places =
            zip3
              (toList (ConstructorInstance.refined instancex))
              (toList (DataInstance.given datax))
              (toList (ConstructorInstance.result instancex))
      -- Where the constructor gives the type a variable of its own, that
      -- variable is what the type has there.
      for_ [(given, made) | (Prelude.False, given, made) <- places] $ \(given, made) ->
        Unify.unify context position given made
      -- Anywhere else, what the type has there is known to be what the
      -- constructor gives it.
      let refine (found, possible) (given, made) = do
            (more, possible') <- Unify.refined (knowing found context) position given made
            -- What it tells of the types this constructor hides is so
            -- wherever they are, and is not kept as something known here.
            taken <- traverse (Unify.absorb (ConstructorInstance.hidden instancex)) more
            pure ([equality | (equality, Prelude.False) <- zip more taken] ++ found, possible && possible')
      -- And the types the constructor says are the same, are.
      foldM refine ([], Prelude.True) ([(given, made) | (Prelude.True, given, made) <- places] ++ ConstructorInstance.equated instancex)
  | otherwise = ([], Prelude.True) <$ Unify.unify context position typex (DataInstance.constructed instancex typeIndex)

-- |
-- What a match on a constructor learns of types, as 'matched' has it,
-- warning where the constructor could not have made what is matched.
matching ::
  Context s scope ->
  Position ->
  DataInstance s scope ->
  Type2.Index scope ->
  ConstructorInstance.ConstructorInstance s scope ->
  Unify.Type s scope ->
  ST s [Equality s scope]
matching context@Context {warnings} position datax typeIndex instancex typex = do
  (equalities, possible) <- matched context position datax typeIndex instancex typex
  unless possible $ modifySTRef warnings (Warning.unreachable position :)
  pure equalities

-- |
-- The context in which what a constructor holds is looked at, where a value
-- of a type is taken apart that is known to be made with that constructor.
-- An instance that is derived looks at what each constructor holds this way.
-- The evidence the value holds for what the constructor requires is not
-- named here: what derived code needs is had from the instance (see
-- 'apart' for the other way).
within ::
  Context s scope ->
  Position ->
  DataInstance s scope ->
  Type2.Index scope ->
  ConstructorInstance.ConstructorInstance s scope ->
  ST s (Context s scope)
within context position datax typeIndex instancex = do
  (equalities, _) <- matched context position datax typeIndex instancex (DataInstance.baseType datax typeIndex)
  pure (knowing equalities context)

-- |
-- What says how a constructor is laid out where derived code makes a value
-- with it, at the instance's types. What the constructor requires of them
-- is asked of the instance, which has to have it: an instance from a
-- @deriving@ clause requires it. Derived code can only make a value of a
-- constructor that makes the type at its parameters, as a constructor that
-- is not declared with its whole type does: one that makes it at types of
-- its own choosing, hides a type or says two types are the same would make
-- a value of another type, or of a type nothing says.
building ::
  String ->
  Context s scope ->
  Position ->
  -- | The types the instance is for.
  DataInstance s scope ->
  ConstructorInstance.ConstructorInstance s scope ->
  ST s (ConstructorInfo s scope)
building className context position datax instancex
  | or (ConstructorInstance.refined instancex)
      || not (null (ConstructorInstance.hidden instancex))
      || not (null (ConstructorInstance.equated instancex)) =
      derivingMade position className
  | otherwise = do
      for_ (zip (toList (ConstructorInstance.result instancex)) (toList (DataInstance.given datax))) $
        \(made, given) -> Unify.unify context position made given
      ConstructorInstance.built context instancex

-- |
-- The context in which what a constructor holds is looked at, as 'within'
-- has it, where what the constructor requires is known as well. The
-- evidence a value holds is named as a match on the constructor names it,
-- so this context is in the scope of that match: after what the
-- constructor holds comes the evidence.
apart ::
  Context s scope ->
  Position ->
  DataInstance s scope ->
  Type2.Index scope ->
  ConstructorInstance.ConstructorInstance s scope ->
  ST s (Context s (Scope.Pattern ':+ scope))
apart context position datax typeIndex instancex = do
  (equalities, _) <- matched context position datax typeIndex instancex (DataInstance.baseType datax typeIndex)
  required <- requirements context (ConstructorInstance.asked instancex)
  let entries = ConstructorInstance.entries instancex
      place = Place {path = id, known = holding id (length entries) required}
  pure (inside place (knowing equalities context))

-- |
-- A context in which more is known of type variables.
knowing :: [Equality s scope] -> Context s scope -> Context s scope
knowing found Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity} =
  Context {termEnvironment, localEnvironment, typeEnvironment, equalities = found ++ equalities, defaulting, generalising, warnings, settling, linearity}

-- |
-- Check the pattern for something a constructor holds.
held :: Place s scope -> Context s scope -> EntryInstance s scope -> Semantic.Pattern Position Resolve scope -> ST s (Pattern s scope)
held place context EntryInstance {quantified = Prelude.False, entry, levity} patternx = checkAt place context levity entry patternx
held _ _ EntryInstance {position, scheme} Semantic.Wildcard {names} = pure Polymorphic {position, scheme, names, counted = Nothing}
-- A match inside what has a @forall@ of its own matches it taken at types
-- yet to be found, as a use of it would be.
held place context instancex@EntryInstance {position, levity} patternx = do
  (typex, taken) <- EntryInstance.takenWith context position instancex
  checked <- checkAt place context levity typex patternx
  pure $ case checked of
    Match {} -> checked {taken}
    _ -> checked

-- |
-- Check the patterns for the things a constructor holds, first to last.
-- What one tells of types is known for the ones after it: two of them may
-- each tell something of the same type, and the second is then read by
-- what the first said. What a constructor in one holds is there for the
-- ones after it as well.
inOrder ::
  Place s scope ->
  Context s scope ->
  [(EntryInstance s scope, Semantic.Pattern Position Resolve scope)] ->
  ST s [Pattern s scope]
inOrder place@Place {path, known} context = go 0 known context
  where
    go index known context = \case
      [] -> pure []
      (entry, patternx) : rest -> do
        patternx <- held (under index known place) context entry patternx
        let known' = given (path . Bound.Select index) patternx ++ known
        rest <- go (index + 1) known' (knowing (learnt patternx) context) rest
        pure (patternx : rest)

-- |
-- Check patterns one after another, each with what a constructor in the
-- ones before it holds.
following ::
  Place s scope ->
  (Place s scope -> a -> ST s (Pattern s scope)) ->
  [a] ->
  ST s [Pattern s scope]
following place@Place {path, known} checking = go 0 known
  where
    go index known = \case
      [] -> pure []
      item : rest -> do
        patternx <- checking (under index known place) item
        rest <- go (index + 1) (given (path . Bound.Select index) patternx ++ known) rest
        pure (patternx : rest)

check ::
  Context s scope ->
  Unify.Type s scope ->
  Unify.Type s scope ->
  Semantic.Pattern Position Resolve scope ->
  ST s (Pattern s scope)
check = checkAt top

-- |
-- Check a pattern at a place inside the whole pattern it is part of.
checkAt ::
  Place s scope ->
  Context s scope ->
  Unify.Type s scope ->
  Unify.Type s scope ->
  Semantic.Pattern Position Resolve scope ->
  ST s (Pattern s scope)
checkAt place@Place {path, known} context@Context {typeEnvironment} levity typex = \case
  -- The type a pattern says is what it is matched against, a type variable
  -- of its own being any type, and the pattern inside is matched as it is.
  Semantic.Signature {names = outer, patternx, startPosition, signature} -> do
    annotation <- Annotation.checkAnnotation context signature
    (said, _) <- instanciate context startPosition (Forall.simplify annotation)
    Unify.unify context startPosition typex said
    patternx <- checkAt place context levity typex patternx
    pure (named outer patternx)
  Semantic.Wildcard {startPosition, names, forced} -> do
    representation <- Representation.known context startPosition typex
    pure Wildcard {startPosition, typex, levity, names, forced, counted = Nothing, representation}
  -- What an anonymous newtype holds is matched as what a constructor holds
  -- with that scheme, or with the types it hides standing for themselves
  -- alone. The newtype is nothing where the program runs, so the pattern
  -- is at the same place.
  Semantic.Unwrap {names = outer, patternx, startPosition} -> do
    (existential, inner) <- Anonymous.opened context startPosition typex
    checked <-
      Unify.quantified inner >>= \case
        Just scheme@ForallOver {parameters, result}
          | existential -> do
              own <- Unify.skolems parameters
              patternx <- checkAt place context Type.lazy (instanced own result) patternx
              pure Opened {position = startPosition, opening = toList own, inner = patternx}
          | otherwise -> held place context (EntryInstance.given startPosition scheme) patternx
        Nothing -> checkAt place context Type.lazy inner patternx
    pure (named outer checked)
  Semantic.Match {startPosition, names, irrefutable, match} -> do
    Unify.mark context startPosition Known levity
    match <- case match of
      Semantic.Constructor
        { constructorPosition,
          constructor,
          patterns
        } ->
          do
            let Constructor.Index {typeIndex, constructorIndex} = constructor
            datax <- do
              let get index = assumeData <$> TypeBinding.content (typeEnvironment Type.! index)
              Builtin.index pure get typeIndex
            datax@DataInstance {constructors} <-
              Simple.Data.instanciate ConstructorInstance.Match context constructorPosition datax
            let instancex = constructors Strict.Vector.! constructorIndex
                entries = ConstructorInstance.entries instancex
                constructorInfo = ConstructorInstance.info instancex
                hidden = ConstructorInstance.hidden instancex
                evident = length (ConstructorInstance.asked instancex)
            equalities <- matching context constructorPosition datax typeIndex instancex typex
            required <- requirements context (ConstructorInstance.asked instancex)
            when (length entries /= length patterns) $ mismatchedConstructorArguments constructorPosition
            -- What the constructor holds evidence for is known in the
            -- patterns for what it holds.
            let around = Place {path, known = holding path (length patterns) required ++ known}
            patterns <-
              fmap Strict.Vector.fromList $
                inOrder around (knowing equalities context) (zip (toList entries) (toList patterns))
            pure $
              Constructor
                { equalities,
                  hidden,
                  required,
                  evident,
                  constructorPosition,
                  constructor,
                  patterns,
                  constructorInfo,
                  multiplicities = EntryInstance.multiplicity <$> entries
                }
      Semantic.Record
        { constructorPosition,
          constructor,
          fields
        } -> do
          let Constructor.Index {typeIndex, constructorIndex} = constructor
          datax <- do
            let get index = assumeData <$> TypeBinding.content (typeEnvironment Type.! index)
            Builtin.index pure get typeIndex
          datax@DataInstance {constructors} <-
            Simple.Data.instanciate ConstructorInstance.Match context constructorPosition datax
          let instancex = constructors Strict.Vector.! constructorIndex
              entries = ConstructorInstance.entries instancex
              constructorInfo = ConstructorInstance.info instancex
              hidden = ConstructorInstance.hidden instancex
              evident = length (ConstructorInstance.asked instancex)
              lookup index = entries Strict.Vector.! index
          equalities <- matching context constructorPosition datax typeIndex instancex typex
          required <- requirements context (ConstructorInstance.asked instancex)
          let around = Place {path, known = holding path (length fields) required ++ known}
              checkField place Semantic.Field {index, field} =
                held place (knowing equalities context) (lookup index) field
          checked <- following around checkField (toList fields)
          let fields' = Strict.Vector.fromList (zipWith (\Semantic.Field {index} field -> Field {index, field}) (toList fields) checked)
          pure $
            Record
              { equalities,
                hidden,
                required,
                evident,
                arity = length entries,
                constructorPosition,
                constructor,
                fields = fields',
                constructorInfo,
                multiplicities = EntryInstance.multiplicity <$> entries
              }
      Semantic.List {items} -> do
        -- The type of the items is known before they are looked at, so
        -- that a number among them may use what is known of it.
        element <- Unify.fresh Core.typex
        Unify.unify context startPosition typex (Core.list element)
        checked <- following place (\place -> checkAt place context Type.lazy element) (toList items)
        items <- case checked of
          first : rest -> pure (Strict.Vector1.fromList' first rest)
          [] -> error "a list pattern with nothing in it"
        pure $ List {items}
      Semantic.Character {character} -> do
        Unify.unify context startPosition typex Core.char
        pure $ Character {character}
      Semantic.String {string} -> do
        Unify.unify context startPosition typex (Core.list Core.char)
        pure $ String {string}
      Semantic.Integer {integer, unboxed} -> do
        let whole = inside place context
        -- An unboxed number, @1#@, is matched against an @Int#@ and
        -- compared as the @Int@ it is.
        compared <- unboxedAt context startPosition unboxed Type2.UnboxedInt Type2.Int typex
        evidence <- Unify.constrain whole startPosition Type2.Num (Type.Substitute.shift compared)
        equal <- Unify.constrain whole startPosition Type2.Eq (Type.Substitute.shift compared)
        pure Integer {integer, unboxed, evidence, equal}
      Semantic.Float {float, unboxed} -> do
        let whole = inside place context
        compared <- unboxedAt context startPosition unboxed Type2.UnboxedDouble Type2.Double typex
        evidence <- Unify.constrain whole startPosition Type2.Fractional (Type.Substitute.shift compared)
        equal <- Unify.constrain whole startPosition Type2.Eq (Type.Substitute.shift compared)
        pure Float {float, unboxed, evidence, equal}
    representation <- Representation.known context startPosition typex
    pure Match {startPosition, names, levity, typex, irrefutable, match, taken = Nothing, representation}

-- |
-- The type a number in a pattern is compared at. One written unboxed, as
-- @1#@, is matched against its unboxed type and compared at the boxed type
-- that it is the value of; any other is compared at the type it is matched
-- against.
unboxedAt ::
  Context s scope ->
  Position ->
  Prelude.Bool ->
  Type2.Index scope ->
  Type2.Index scope ->
  Unify.Type s scope ->
  ST s (Unify.Type s scope)
unboxedAt context position unboxed unboxedType boxedType typex
  | unboxed = do
      Unify.unify context position typex (Core.constructor unboxedType)
      pure (Core.constructor boxedType)
  | otherwise = pure typex

-- |
-- A match on something a value holds that the pattern does not say: the
-- evidence, which is held after everything else.
unnamed :: Position -> Int -> Solved.Field Position Check scope
unnamed startPosition index =
  Solved.Field
    { index,
      field = heldEvidence startPosition
    }

-- |
-- A name for evidence a value holds. Nothing reads its type but its levity,
-- so the type it is given is only its levity again.
heldEvidence :: Position -> Solved.Pattern Position Check scope
heldEvidence startPosition =
  Solved.Wildcard
    { startPosition,
      typex = Solved (Core.mono Type.lazy Type.lazy),
      names = Map.empty,
      forced = Prelude.False
    }

-- |
-- The levity of what is matched, as Core is told it. What is not boxed is
-- always evaluated, and Core is told how it is kept.
kept :: Representation -> Core.Type scope -> Core.Type scope
kept representation levity = case representation of
  Boxed -> levity
  _ -> Representation.strictly representation

solve :: Context s scope -> Pattern s scope -> Unify.Solve s (Solved.Pattern Position Check scope)
solve context patternx = solving Prelude.False (augment patternx context) context patternx

-- |
-- Solve a pattern that is part of one whose context is given: the evidence
-- a number is compared with is solved there.
solving ::
  -- | Whether it is inside a lazy pattern, so that what it names is only
  -- worked out when it is asked for.
  Prelude.Bool ->
  Context s (Scope.Pattern ':+ scope) ->
  Context s scope ->
  Pattern s scope ->
  Unify.Solve s (Solved.Pattern Position Check scope)
solving late whole context = \case
  Wildcard {startPosition, levity, typex, names, forced, representation} -> do
    levity <- Unify.solve context startPosition levity
    representation <- representation
    typex <- Unify.solve context startPosition typex
    -- A name for a value of an unboxed type holds the value: it is bound
    -- strictly, or forced where it is bound.
    let lazy = case levity of
          Core.Constructor Type2.Lazy -> not forced
          _ -> Prelude.False
        bound
          | not (null names), representation /= Boxed, lazy || late = lazyUnboxed startPosition
          | otherwise = typex
    pure Solved.Wildcard {startPosition, typex = Solved (Core.mono (kept representation levity) bound), names, forced}
  -- What an anonymous newtype holds is what is matched.
  Opened {inner} -> solving late whole context inner
  -- What is held has a @forall@ of its own, and the name has that type.
  Polymorphic {position, scheme, names} -> do
    scheme <- Unify.solve context position scheme
    pure Solved.Wildcard {startPosition = position, typex = Solved scheme, names, forced = Prelude.False}
  Match {startPosition, levity, typex, names, irrefutable, match, taken, representation} -> do
    instanciation <- case taken of
      Nothing -> pure Nothing
      Just taken -> Just <$> Unify.solveEvidence context startPosition taken
    levity <- Unify.solve context startPosition levity
    representation <- representation
    typex <- Unify.solve context startPosition typex
    -- What the whole of it is named is a value as well.
    typex <-
      if representation /= Boxed && not (null names) && (late || irrefutable)
        then lazyUnboxed startPosition
        else pure typex
    late <- pure (late || irrefutable)
    match <- case match of
      Constructor
        { constructorPosition,
          constructor,
          patterns,
          evident,
          constructorInfo
        } -> do
          patterns <- traverse (solving late whole context) patterns
          -- The evidence the value holds is matched as well, so that it has
          -- a name: it comes after everything the pattern says.
          patterns <- pure (patterns <> Strict.Vector.replicate evident (heldEvidence constructorPosition))
          constructorInfo <- ConstructorInfo.solve context constructorInfo
          pure
            Solved.Constructor
              { constructorPosition,
                constructor,
                patterns,
                constructorInfo = Solved constructorInfo,
                failable = Unused
              }
      Record
        { constructorPosition,
          constructor,
          fields,
          evident,
          arity,
          constructorInfo
        } -> do
          let solveField Field {index, field} = do
                field <- solving late whole context field
                pure Solved.Field {index, field}
          fields <- traverse solveField fields
          fields <- pure $ fields <> Strict.Vector.fromList (unnamed constructorPosition <$> [arity .. arity + evident - 1])
          constructorInfo <- ConstructorInfo.solve context constructorInfo
          pure
            Solved.Record
              { constructorPosition,
                constructor,
                fields,
                constructorInfo = Solved constructorInfo,
                failable = Unused
              }
      List {items} -> do
        items <- traverse (solving late whole context) items
        pure Solved.List {items}
      Integer {integer, unboxed, evidence, equal} -> do
        evidence <- Unify.solveEvidence whole startPosition evidence
        equal <- Unify.solveEvidence whole startPosition equal
        pure
          Solved.Integer
            { integer,
              unboxed,
              evidence = Solved evidence,
              equal = Solved equal
            }
      Float {float, unboxed, evidence, equal} -> do
        evidence <- Unify.solveEvidence whole startPosition evidence
        equal <- Unify.solveEvidence whole startPosition equal
        pure
          Solved.Float
            { float,
              unboxed,
              evidence = Solved evidence,
              equal = Solved equal
            }
      Character {character} ->
        pure $ Solved.Character {character}
      String {string} ->
        pure $ Solved.String {string}
    pure
      Solved.Match
        { startPosition,
          typex = Solved (Core.mono (kept representation levity) typex),
          names,
          -- What is matched has one type, and is taken at its levity, or
          -- with the evidence its scheme requires.
          instanciation = Solved $ case instanciation of
            Nothing -> Strict.Vector.empty ::<> Mono {levity = kept representation levity}
            Just instanciation -> instanciation,
          irrefutable,
          match
        }
