{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What a term is defined by: its equations; one name out of a pattern
-- binding ('Piece'); the right-hand side a pattern binding's names share
-- ('Shared'); or a function of C, imported or exported. Before checking,
-- equations whose signature has a written @forall@ are 'Scoped': its type
-- variables are in scope in them. The indexes say whether there is a
-- signature ('Mark') and whether it is a shared right-hand side ('Source').
module Semantic.Tree.Definition2 where

import qualified Core.Tree.Instanciation as Simple
import Data.Kind (Type)
import Semantic.Connect (Connect (..))
import Semantic.FreeVariables (FreeTermVariables (..))
import qualified Semantic.FreeVariables as FreeTermVariables
import qualified Semantic.FreeVariables as FreeVariables
import qualified Semantic.Index.Term as Term
import Semantic.Layout (Layout)
import Semantic.Scope (Environment (..), Local)
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Resolve, Stage)
import qualified Semantic.Tree.Combinators.Inferred as Inferred
import Semantic.Tree.Definition (Definition)
import Semantic.Tree.Pattern (Pattern)
import Semantic.Tree.RightHandSide (RightHandSide)
import qualified Core.Marshal as Marshal
import Data.Text (Text)
import Syntax.Position (Position)

data Mark
  = Annotated
  | Inferred

type Annotated = 'Annotated

type Inferred = 'Inferred

data Source
  = Single
  | Share

type Single = 'Single

type Share = 'Share

type Definition2 :: Source -> Mark -> Layout -> Stage -> Environment -> Type
data Definition2 source mark layout stage scope where
  Scoped :: !(Definition layout Resolve (Local ':+ scope)) -> Definition2 Single Annotated layout Resolve scope
  Definition :: !(Definition layout stage scope) -> Definition2 Single mark layout stage scope
  Piece :: !(Choice stage scope) -> Definition2 Single mark layout stage scope
  Shared :: !(RightHandSide layout stage scope) -> Definition2 Share Inferred layout stage scope
  Foreign :: !ForeignCall -> Definition2 Single Annotated layout stage scope
  -- | A definition that a foreign export makes, which C calls by a name.
  Exported :: !ForeignCall -> !(Definition2 Single Annotated layout stage scope) -> Definition2 Single Annotated layout stage scope

instance Scope.Show (Definition2 source mark layout stage) where
  showsPrec = showsPrec

instance Show (Definition2 source mark layout stage scope) where
  showsPrec d (Scoped definition) =
    showParen (d > 10) $
      showString "Scoped " . showsPrec 11 definition
  showsPrec d (Definition definition) =
    showParen (d > 10) $
      showString "Definition " . showsPrec 11 definition
  showsPrec d (Piece choice) =
    showParen (d > 10) $ showString "Piece " . showsPrec 11 choice
  showsPrec d (Shared definition) =
    showParen (d > 10) $ showString "Shared " . showsPrec 11 definition
  showsPrec d (Foreign call) =
    showParen (d > 10) $ showString "Foreign " . showsPrec 11 call
  showsPrec d (Exported call definition) =
    showParen (d > 10) $ showString "Exported " . showsPrec 11 call . showString " " . showsPrec 11 definition

instance Shift0.Functor (Definition2 source mark stage layout) where
  map = Shift.mapDefault

instance Shift.Functor (Definition2 source mark stage layout) where
  map category = \case
    Scoped definition -> Scoped (Shift.map (Shift.Over category) definition)
    Definition definition -> Definition (Shift.map category definition)
    Piece choice -> Piece (Shift.map category choice)
    Shared definition -> Shared (Shift.map category definition)
    Foreign call -> Foreign call
    Exported call definition -> Exported call (Shift.map category definition)

instance FreeTermVariables (Definition2 source mark) where
  freeTermVariables target = \case
    Scoped definition ->
      freeTermVariables (FreeTermVariables.Over target) definition
    Definition definition -> freeTermVariables target definition
    Piece Choice {index} -> FreeVariables.term target index
    Shared definition -> freeTermVariables target definition
    Foreign _ -> mempty
    Exported _ definition -> freeTermVariables target definition

instance Connect (Definition2 source mark) where
  connect = \case
    Scoped definition -> Scoped (connect definition)
    Definition definition -> Definition (connect definition)
    Piece choice -> Piece choice
    Shared definition -> Shared (connect definition)
    Foreign call -> Foreign call
    Exported call definition -> Exported call (connect definition)
  seperate = \case
    Definition definition -> Definition (seperate definition)
    Piece choice -> Piece choice
    Shared definition -> Shared (seperate definition)
    Foreign call -> Foreign call
    Exported call definition -> Exported call (seperate definition)

-- |
-- A function of C, by its name there. What it is given and gives is said by
-- the type written for it.
data ForeignCall = ForeignCall
  { foreignPosition :: !Position,
    target :: !Marshal.Target,
    symbol :: !Text,
    -- | What C is given and gives, once that is worked out, where the
    -- type is checked.
    marshalled :: !(Maybe Marshal.Call)
  }
  deriving (Show)

data Choice stage scope = Choice
  { position :: !Position,
    index :: !(Term.Index scope),
    -- | What the whole is taken at, where the pattern is matched. Brazy's
    -- checker matches a pattern against one type, so a whole with a
    -- @forall@ is taken at one type first.
    indexInstanciation :: !(Inferred.Inferred Simple.Instanciation stage scope),
    bound :: !Term.Bound,
    instanciation :: !(Inferred.Inferred Simple.Instanciation stage scope),
    patternx :: Pattern Position stage scope
  }
  deriving (Show)

instance Shift0.Functor (Choice stage) where
  map = Shift.mapDefault

instance Shift.Functor (Choice stage) where
  map category Choice {position, index, indexInstanciation, bound, instanciation, patternx} =
    Choice
      { position,
        index = Shift.map category index,
        indexInstanciation = Shift.map category indexInstanciation,
        bound,
        instanciation = Shift.map category instanciation,
        patternx = Shift.map category patternx
      }
