{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Types as they are written, with names resolved. Kinds and levities are
-- written as types too, so this has what only they use, such as 'Levity'
-- and 'SmallType'. What is marked 'Unsupported' is only here before
-- checking. Once checked, a use of a type synonym holds what it stands for.
module Semantic.Tree.Type where

import {-# SOURCE #-} qualified Core.Tree.Type as Simple
import qualified Data.Strict.Maybe as Strict (Maybe)
import qualified Data.Strict.Vector1 as Strict (Vector1)
import qualified Data.Strict.Vector2 as Strict (Vector2)
import Semantic.FreeVariables (FreeTypeVariables (..))
import qualified Semantic.FreeVariables as FreeVariables
import qualified Semantic.Index.Local as Local
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check, Equal (..), IsResolve (..), Unsupported)
import {-# SOURCE #-} Semantic.Tree.Scheme (Scheme)
import {-# SOURCE #-} qualified Semantic.Tree.Scheme as Scheme (anonymize)
import Prelude hiding (Bool (False, True))
import qualified Prelude

data Type position stage scope
  = Variable
      { startPosition :: !position,
        variable :: !(Local.Index scope)
      }
  | Constructor
      { startPosition :: !position,
        constructorPosition :: !position,
        constructor :: !(Type2.Index scope),
        synonym :: !(Synonym stage scope)
      }
  | List
      { startPosition :: !position,
        element :: !(Type position stage scope)
      }
  | Tuple
      { startPosition :: !position,
        elements :: !(Strict.Vector2 (Type position stage scope))
      }
  | Call
      { startPosition :: !position,
        function :: !(Type position stage scope),
        argument :: !(Type position stage scope)
      }
  | -- | A function. Its multiplicity is the one written, as in
    -- @a %1 -> b@ or @a %m -> b@, or @Many@ where none is.
    Function
      { startPosition :: !position,
        parameter :: !(Type position stage scope),
        operatorPosition :: !position,
        multiplicity :: !(Strict.Maybe (Type position stage scope)),
        result :: !(Type position stage scope)
      }
  | -- | A function that is given its argument evaluated: @!a -> b@.
    StrictFunction
      { startPosition :: !position,
        parameter :: !(Type position stage scope),
        operatorPosition :: !position,
        multiplicity :: !(Strict.Maybe (Type position stage scope)),
        result :: !(Type position stage scope)
      }
  | -- | A function whose parameter has a scheme of its own, as in
    -- @(forall a. a -> a) -> b@ or @(forall a. Num a => a) -> b@, or a
    -- levity written for it, as in @~!s a -> b@.
    SchemeFunction
      { startPosition :: !position,
        parameterScheme :: !(Scheme position stage scope),
        operatorPosition :: !position,
        multiplicity :: !(Strict.Maybe (Type position stage scope)),
        result :: !(Type position stage scope)
      }
  | -- | A type with a @forall@ of its own, where a type goes, as in
    -- @Int -> forall a. a -> a@ or @[forall a. a -> a]@.
    Quantified
      { startPosition :: !position,
        scheme :: !(Scheme position stage scope)
      }
  | -- | An anonymous newtype, as QML's quantified types are, around a
    -- type. One that hides types holds a 'Quantified' with the types it
    -- hides as its variables.
    Anonymous
      { startPosition :: !position,
        existential :: !Prelude.Bool,
        inner :: !(Type position stage scope)
      }
  | -- | What a scheme that names parameters gives: so many parameters, given
    -- all at once, and then what is given for them. What is inside is the
    -- function it would be if they were written with arrows, and its first
    -- so many arrows are the parameters (see "Syntax.Tree.Type").
    Parameters
      { startPosition :: !position,
        count :: !Prelude.Int,
        inner :: !(Type position stage scope)
      }
  | LiftedList
      { startPosition :: !position,
        items :: !(Strict.Vector1 (Type position stage scope))
      }
  | Type
      { startPosition :: !position,
        universe :: !(Type position stage scope),
        unsupported :: !(Unsupported stage)
      }
  | SmallType
      { startPosition :: !position
      }
  | -- | The kind of the types whose values are kept as a representation
    -- says, @TYPE r@.
    Represented
      { startPosition :: !position,
        representation :: !(Type position stage scope)
      }
  | Constraint
      {startPosition :: !position}
  | Small
      { startPosition :: !position,
        unsupported :: !(Unsupported stage)
      }
  | Large
      { startPosition :: !position,
        unsupported :: !(Unsupported stage)
      }
  | Universe
      { startPosition :: !position,
        unsupported :: !(Unsupported stage)
      }
  | Levity
      {startPosition :: !position}
  | Multiplicity
      {startPosition :: !position}
  | Representation
      {startPosition :: !position}
  deriving (Show, Eq)

instance Shift0.Functor (Type stage position) where
  map = Shift.mapDefault

instance Shift.Functor (Type stage position) where
  map category = \case
    Variable {startPosition, variable} ->
      Variable
        { startPosition,
          variable = Shift.map category variable
        }
    Constructor {startPosition, constructorPosition, constructor, synonym} ->
      Constructor
        { startPosition,
          constructorPosition,
          constructor = Shift.map category constructor,
          synonym = Shift.map category synonym
        }
    List {startPosition, element} ->
      List
        { startPosition,
          element = Shift.map category element
        }
    Tuple {startPosition, elements} ->
      Tuple
        { startPosition,
          elements = fmap (Shift.map category) elements
        }
    Call {startPosition, function, argument} ->
      Call
        { startPosition,
          function = Shift.map category function,
          argument = Shift.map category argument
        }
    Function {startPosition, parameter, operatorPosition, multiplicity, result} ->
      Function
        { startPosition,
          parameter = Shift.map category parameter,
          operatorPosition,
          multiplicity = fmap (Shift.map category) multiplicity,
          result = Shift.map category result
        }
    StrictFunction {startPosition, parameter, operatorPosition, multiplicity, result} ->
      StrictFunction
        { startPosition,
          parameter = Shift.map category parameter,
          operatorPosition,
          multiplicity = fmap (Shift.map category) multiplicity,
          result = Shift.map category result
        }
    SchemeFunction {startPosition, parameterScheme, operatorPosition, multiplicity, result} ->
      SchemeFunction
        { startPosition,
          parameterScheme = Shift.map category parameterScheme,
          operatorPosition,
          multiplicity = fmap (Shift.map category) multiplicity,
          result = Shift.map category result
        }
    Quantified {startPosition, scheme} ->
      Quantified
        { startPosition,
          scheme = Shift.map category scheme
        }
    Anonymous {startPosition, existential, inner} ->
      Anonymous {startPosition, existential, inner = Shift.map category inner}
    Parameters {startPosition, count, inner} ->
      Parameters {startPosition, count, inner = Shift.map category inner}
    LiftedList {startPosition, items} ->
      LiftedList
        { startPosition,
          items = fmap (Shift.map category) items
        }
    Type {startPosition, universe, unsupported} ->
      Type
        { startPosition,
          universe = Shift.map category universe,
          unsupported
        }
    SmallType {startPosition} -> SmallType {startPosition}
    Represented {startPosition, representation} ->
      Represented {startPosition, representation = Shift.map category representation}
    Constraint {startPosition} -> Constraint {startPosition}
    Small {startPosition, unsupported} -> Small {startPosition, unsupported}
    Large {startPosition, unsupported} -> Large {startPosition, unsupported}
    Universe {startPosition, unsupported} -> Universe {startPosition, unsupported}
    Levity {startPosition} -> Levity {startPosition}
    Multiplicity {startPosition} -> Multiplicity {startPosition}
    Representation {startPosition} -> Representation {startPosition}

instance FreeTypeVariables (Type position) where
  freeTypeVariables target = \case
    Variable {} -> []
    Constructor {constructor} -> FreeVariables.type2 target constructor
    List {element} -> freeTypeVariables target element
    Tuple {elements} -> foldMap (freeTypeVariables target) elements
    Call {function, argument} ->
      concat
        [ freeTypeVariables target function,
          freeTypeVariables target argument
        ]
    Function {parameter, multiplicity, result} ->
      concat
        [ freeTypeVariables target parameter,
          foldMap (freeTypeVariables target) multiplicity,
          freeTypeVariables target result
        ]
    StrictFunction {parameter, multiplicity, result} ->
      concat
        [ freeTypeVariables target parameter,
          foldMap (freeTypeVariables target) multiplicity,
          freeTypeVariables target result
        ]
    SchemeFunction {parameterScheme, multiplicity, result} ->
      concat
        [ freeTypeVariables target parameterScheme,
          foldMap (freeTypeVariables target) multiplicity,
          freeTypeVariables target result
        ]
    Quantified {scheme} -> freeTypeVariables target scheme
    Anonymous {inner} -> freeTypeVariables target inner
    Parameters {inner} -> freeTypeVariables target inner
    LiftedList {items} -> foldMap (freeTypeVariables target) items
    Type {universe} -> freeTypeVariables target universe
    SmallType {} -> []
    Constraint {} -> []
    Small {} -> []
    Large {} -> []
    Universe {} -> []
    Levity {} -> []
    Multiplicity {} -> []
    Representation {} -> []
    Represented {representation} -> freeTypeVariables target representation

data Synonym stage scope where
  NoSynonym :: Synonym stage scope
  Synonym :: !Int -> !(Simple.Type (Scope.Local ':+ scope)) -> Synonym Check scope

instance Show (Synonym stage scope) where
  showsPrec d = \case
    NoSynonym -> showString "NoSynonym"
    Synonym length synonym ->
      showParen (d > 10) $
        showsPrec 11 "Synonym "
          . showsPrec 11 length
          . showString " "
          . showsPrec 11 synonym

instance (IsResolve stage) => Eq (Synonym stage scope) where
  synonym == synonym'
    | Refl <- isResolve :: Unsupported stage,
      NoSynonym <- synonym,
      NoSynonym <- synonym' =
        Prelude.True

instance Shift0.Functor (Synonym stage) where
  map = Shift.mapDefault

instance Shift.Functor (Synonym stage) where
  map category = \case
    NoSynonym -> NoSynonym
    Synonym length synonym -> Synonym length (Shift.map (Shift.Over category) synonym)

anonymize :: Type position stage scope -> Type () stage scope
anonymize = \case
  Variable {variable} ->
    Variable
      { startPosition = (),
        variable
      }
  Constructor {constructor, synonym} ->
    Constructor
      { startPosition = (),
        constructorPosition = (),
        constructor,
        synonym
      }
  List {element} ->
    List
      { startPosition = (),
        element = anonymize element
      }
  Tuple {elements} ->
    Tuple
      { startPosition = (),
        elements = fmap anonymize elements
      }
  Call {function, argument} ->
    Call
      { startPosition = (),
        function = anonymize function,
        argument = anonymize argument
      }
  Function {parameter, multiplicity, result} ->
    Function
      { startPosition = (),
        parameter = anonymize parameter,
        operatorPosition = (),
        multiplicity = fmap anonymize multiplicity,
        result = anonymize result
      }
  StrictFunction {parameter, multiplicity, result} ->
    StrictFunction
      { startPosition = (),
        parameter = anonymize parameter,
        operatorPosition = (),
        multiplicity = fmap anonymize multiplicity,
        result = anonymize result
      }
  SchemeFunction {parameterScheme, multiplicity, result} ->
    SchemeFunction
      { startPosition = (),
        parameterScheme = Scheme.anonymize parameterScheme,
        operatorPosition = (),
        multiplicity = fmap anonymize multiplicity,
        result = anonymize result
      }
  Quantified {scheme} ->
    Quantified
      { startPosition = (),
        scheme = Scheme.anonymize scheme
      }
  Anonymous {existential, inner} ->
    Anonymous {startPosition = (), existential, inner = anonymize inner}
  Parameters {count, inner} ->
    Parameters {startPosition = (), count, inner = anonymize inner}
  LiftedList {items} ->
    LiftedList
      { startPosition = (),
        items = fmap anonymize items
      }
  Type {universe, unsupported} ->
    Type
      { startPosition = (),
        universe = anonymize universe,
        unsupported
      }
  SmallType {} -> SmallType {startPosition = ()}
  Constraint {} -> Constraint {startPosition = ()}
  Small {unsupported} -> Small {startPosition = (), unsupported}
  Large {unsupported} -> Large {startPosition = (), unsupported}
  Universe {unsupported} -> Universe {startPosition = (), unsupported}
  Levity {} -> Levity {startPosition = ()}
  Multiplicity {} -> Multiplicity {startPosition = ()}
  Representation {} -> Representation {startPosition = ()}
  Represented {representation} -> Represented {startPosition = (), representation = anonymize representation}
