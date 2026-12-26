{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Patterns. A pattern either matches anything ('Wildcard') or looks at the
-- value ('Match'), and either may give the whole value names: that is how
-- a variable, and a pattern with @\@@, are kept. A pattern with a type
-- written for it is only here before checking.
module Semantic.Tree.Pattern where

import qualified Core.Tree.Evidence as Simple
import qualified Core.Tree.Forall as Core (Forall)
import qualified Core.Tree.Forall as Forall (mono)
import qualified Core.Tree.Type as Core (Type)
import qualified Core.Tree.Instanciation as Core (Instanciation)
import Data.Foldable (toList)
import Data.Kind (Constraint, Type)
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Strict.Vector1 as Strict (Vector1)
import qualified Data.Vector.Strict as Strict (Vector)
import Semantic.Tree.Info.Constructor (ConstructorInfo)
import qualified Semantic.Index.Constructor as Constructor (Index (..))
import Semantic.Index.Term (Bound (..))
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check, Resolve, Stage)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import Semantic.Tree.Scheme (Scheme)
import Syntax.Position (Position)
import Syntax.StringLiteral (StringLiteral)
import Syntax.Variable (Variable)
import Prelude hiding (Bool (False, True), Bounded, Either (Left, Right), head, tail)
import qualified Prelude

data Pattern position stage scope
  = Wildcard
      { startPosition :: !position,
        typex :: !(Inferred Core.Forall stage scope),
        names :: !(Map Variable position),
        -- | Whether what it is matched against is evaluated: a bang
        -- pattern, @!x@ or @!_@.
        forced :: !Prelude.Bool
      }
  | Match
      { startPosition :: !position,
        typex :: !(Inferred Core.Forall stage scope),
        names :: !(Map Variable position),
        instanciation :: !(Inferred Core.Instanciation stage scope),
        irrefutable :: !Prelude.Bool,
        match :: !(Bindings position stage scope)
      }
  | -- | What an anonymous newtype holds, matched, @newtype p@. The checker
    -- leaves the pattern inside, so only the resolver makes these.
    Unwrap
      { names :: !(Map Variable position),
        patternx :: !(Pattern position stage scope),
        startPosition :: !position
      }
  | -- | A pattern that says its type, @(x :: t)@. The checker reads the
    -- type and leaves the pattern inside, so only the resolver makes these.
    Signature
      { names :: !(Map Variable position),
        patternx :: !(Pattern position stage scope),
        startPosition :: !position,
        signature :: !(Scheme position stage scope)
      }
  deriving (Show)

instance Shift0.Functor (Pattern position stage) where
  map = Shift.mapDefault

instance Shift.Functor (Pattern position stage) where
  map category = relocate category (Shift.Over category)

-- |
-- Move a pattern from one scope to another. What a literal is compared
-- with is in the scope of the whole pattern it is part of, where what the
-- constructors before it hold is named, and that is moved the second way:
-- for a pattern that is moved as a whole, the same way under that scope,
-- but for one that is taken out of the pattern it is part of, by where it
-- was in it.
relocate ::
  Shift.Category scope scope' ->
  Shift.Category (Scope.Pattern ':+ scope) (Scope.Pattern ':+ scope') ->
  Pattern position stage scope ->
  Pattern position stage scope'
relocate category inside = \case
  Wildcard {startPosition, typex, names, forced} ->
    Wildcard
      { startPosition,
        typex = Shift.map category typex,
        names,
        forced
      }
  Match {startPosition, typex, names, instanciation, irrefutable, match} ->
    Match
      { startPosition,
        typex = Shift.map category typex,
        names,
        instanciation = Shift.map category instanciation,
        irrefutable,
        match = relocateBindings category inside match
      }
  Unwrap {names, patternx, startPosition} ->
    Unwrap {names, patternx = relocate category inside patternx, startPosition}
  Signature {names, patternx, startPosition, signature} ->
    Signature
      { names,
        patternx = relocate category inside patternx,
        startPosition,
        signature = Shift.map category signature
      }

data Bindings position stage scope
  = Constructor
      { constructorPosition :: !position,
        constructor :: !(Constructor.Index scope),
        patterns :: !(Strict.Vector (Pattern position stage scope)),
        failable :: !(Failable stage),
        constructorInfo :: !(Inferred ConstructorInfo stage scope)
      }
  | Record
      { constructorPosition :: !position,
        constructor :: !(Constructor.Index scope),
        fields :: !(Strict.Vector (Field position stage scope)),
        failable :: !(Failable stage),
        constructorInfo :: !(Inferred ConstructorInfo stage scope)
      }
  | -- | A number, which what is matched is compared with. The evidence for
    -- that is in the scope of the whole pattern this is part of, so that it
    -- may be what a constructor before it holds.
    -- An unboxed one, @1#@, is matched against an @Int#@, and compared as
    -- the @Int@ it is.
    Integer
      { integer :: !Integer,
        unboxed :: !Prelude.Bool,
        evidence :: !(Inferred Simple.Evidence stage (Scope.Pattern ':+ scope)),
        equal :: !(Inferred Simple.Evidence stage (Scope.Pattern ':+ scope))
      }
  | Float
      { float :: !Rational,
        unboxed :: !Prelude.Bool,
        evidence :: !(Inferred Simple.Evidence stage (Scope.Pattern ':+ scope)),
        equal :: !(Inferred Simple.Evidence stage (Scope.Pattern ':+ scope))
      }
  | Character
      { character :: !Char
      }
  | String
      { string :: !StringLiteral
      }
  | List
      { items :: !(Strict.Vector1 (Pattern position stage scope))
      }
  deriving (Show)

instance Shift0.Functor (Bindings position stage) where
  map = Shift.mapDefault

instance Shift.Functor (Bindings position stage) where
  map category = relocateBindings category (Shift.Over category)

relocateBindings ::
  Shift.Category scope scope' ->
  Shift.Category (Scope.Pattern ':+ scope) (Scope.Pattern ':+ scope') ->
  Bindings position stage scope ->
  Bindings position stage scope'
relocateBindings category inside = \case
  Constructor {constructorPosition, constructor, patterns, failable, constructorInfo} ->
    Constructor
      { constructorPosition,
        constructor = Shift.map category constructor,
        patterns = fmap (relocate category inside) patterns,
        failable,
        constructorInfo = Shift.map category constructorInfo
      }
  Record {constructorPosition, constructor, fields, failable, constructorInfo} ->
    Record
      { constructorPosition,
        constructor = Shift.map category constructor,
        fields = fmap (relocateField category inside) fields,
        failable,
        constructorInfo = Shift.map category constructorInfo
      }
  Integer {integer, unboxed, evidence, equal} ->
    Integer
      { integer,
        unboxed,
        evidence = Shift.map inside evidence,
        equal = Shift.map inside equal
      }
  Float {float, unboxed, evidence, equal} ->
    Float
      { float,
        unboxed,
        evidence = Shift.map inside evidence,
        equal = Shift.map inside equal
      }
  Character {character} ->
    Character {character}
  String {string} ->
    String
      { string
      }
  List {items} ->
    List
      { items = fmap (relocate category inside) items
      }

data Failable stage where
  Exhaustive :: Failable Resolve
  Failable :: Failable Resolve
  Unused :: Failable Check

instance Show (Failable stage) where
  showsPrec _ = \case
    Exhaustive -> showString "Exhaustive"
    Failable -> showString "Failable"
    Unused -> showString "Unused"

data Field position stage scope = Field
  { index :: !Int,
    field :: !(Pattern position stage scope)
  }
  deriving (Show)

instance Shift0.Functor (Field position stage) where
  map = Shift.mapDefault

instance Shift.Functor (Field position stage) where
  map category = relocateField category (Shift.Over category)

relocateField ::
  Shift.Category scope scope' ->
  Shift.Category (Scope.Pattern ':+ scope) (Scope.Pattern ':+ scope') ->
  Field position stage scope ->
  Field position stage scope'
relocateField category inside Field {index, field} = Field {index, field = relocate category inside field}

lazy :: Pattern position stage scope -> Pattern position stage scope
lazy = \case
  Wildcard {startPosition, typex, names, forced} -> Wildcard {startPosition, typex, names, forced}
  Match {startPosition, typex, names, instanciation, match} ->
    Match
      { startPosition,
        typex,
        names,
        instanciation,
        irrefutable = Prelude.True,
        match
      }
  Signature {names, patternx, startPosition, signature} -> Signature {names, patternx = lazy patternx, startPosition, signature}
  Unwrap {names, patternx, startPosition} -> Unwrap {names, patternx = lazy patternx, startPosition}

type NeverFails :: (Type -> Stage -> Environment -> Type) -> Constraint
class NeverFails patternx where
  neverFails :: patternx position Resolve scope -> Prelude.Bool

instance NeverFails Pattern where
  neverFails = \case
    Wildcard {} -> Prelude.True
    Signature {patternx} -> neverFails patternx
    Unwrap {patternx} -> neverFails patternx
    Match {irrefutable, match}
      | irrefutable -> Prelude.True
      | otherwise -> neverFails match

instance NeverFails Bindings where
  neverFails = \case
    Constructor {failable, patterns} -> case failable of
      Exhaustive -> all neverFails patterns
      Failable -> Prelude.False
    Record {failable, fields} -> case failable of
      Exhaustive -> all neverFails fields
      Failable -> Prelude.False
    Integer {} -> Prelude.False
    Float {} -> Prelude.False
    Character {} -> Prelude.False
    String {} -> Prelude.False
    List {} -> Prelude.False

instance NeverFails Field where
  neverFails Field {field} = neverFails field

type Anonymize :: (Type -> Stage -> Environment -> Type) -> Constraint
class Anonymize patternx where
  anonymize :: patternx position resolve scope -> patternx () resolve scope
  anonymize = within Prelude.False

  -- | The same, for a pattern that may be inside one that is lazy. Nothing
  -- of what a lazy pattern is matched against is looked at until something
  -- it binds is wanted, and that goes for the patterns inside it: they are
  -- lazy too. Inside a lazy pattern a bang only says what a name is when it
  -- is wanted, and that is evaluated then anyway.
  within :: Prelude.Bool -> patternx position resolve scope -> patternx () resolve scope

instance Anonymize Pattern where
  within outer = \case
    Wildcard {names, typex, forced} ->
      Wildcard {startPosition = (), names = Map.map (const ()) names, typex, forced = forced && not outer}
    Match {names, typex, irrefutable, instanciation, match} ->
      Match
        { startPosition = (),
          typex,
          names = Map.map (const ()) names,
          instanciation,
          irrefutable = lazily,
          match = within lazily match
        }
      where
        lazily = outer || irrefutable
    Signature {} -> error "a pattern the checker does not leave"
    Unwrap {} -> error "a pattern the checker does not leave"

instance Anonymize Bindings where
  within outer = \case
    Constructor {constructor, patterns, failable, constructorInfo} ->
      Constructor
        { constructorPosition = (),
          constructor,
          failable,
          patterns = within outer <$> patterns,
          constructorInfo
        }
    Record {constructor, fields, failable, constructorInfo} ->
      Record
        { constructorPosition = (),
          constructor,
          failable,
          fields = within outer <$> fields,
          constructorInfo
        }
    Integer {integer, unboxed, evidence, equal} ->
      Integer {integer, unboxed, evidence, equal}
    Float {float, unboxed, evidence, equal} ->
      Float {float, unboxed, evidence, equal}
    Character {character} ->
      Character {character}
    String {string} ->
      String {string}
    List {items} ->
      List
        { items = within outer <$> items
        }

instance Anonymize Field where
  within outer Field {index, field} =
    Field
      { index,
        field = within outer field
      }

variable :: Position -> Variable -> Pattern Position Resolve scope
variable position name =
  Wildcard
    { startPosition = position,
      typex = Inferred,
      names = Map.singleton name position,
      forced = Prelude.False
    }

-- |
-- The type of a pattern made after checking, of which nothing is read but
-- its levity.
levityOnly :: Core.Type scope -> Core.Forall scope
levityOnly levity = Forall.mono levity levity

data Bounded scope = Bounded !Bound !Prelude.Bool !(Core.Forall scope)

instance Shift0.Functor Bounded where
  map = Shift.mapDefault

instance Shift.Functor Bounded where
  map category (Bounded bound lazy levity) = Bounded bound lazy (Shift.map category levity)

recursive :: Prelude.Bool -> Pattern position Check scope -> [Bounded scope]
recursive lazy patternx = case patternx of
  Wildcard {typex = Solved typex} -> [Bounded At lazy typex]
  Match {typex = Solved typex, match, irrefutable} ->
    Bounded At lazy typex : children (lazy || irrefutable) match
  Signature {} -> error "a pattern the checker does not leave"
  Unwrap {} -> error "a pattern the checker does not leave"

children :: Prelude.Bool -> Bindings position Check scope -> [Bounded scope]
children lazy = \case
  Constructor {patterns} -> do
    (i, patternx) <- zip [0 ..] $ toList patterns
    Bounded bound lazy levity <- recursive lazy patternx
    [Bounded (Select i bound) lazy levity]
  Record {fields} -> do
    (i, patternx) <- zip [0 ..] $ toList fields
    Bounded bound lazy levity <- recursive lazy (field patternx)
    [Bounded (Select i bound) lazy levity]
  Integer {} -> []
  Float {} -> []
  Character {} -> []
  String {} -> []
  List {items} -> do
    (i, patternx) <- zip [0 ..] $ toList items
    Bounded bound lazy levity <- recursive lazy patternx
    [Bounded (Select i bound) lazy levity]
