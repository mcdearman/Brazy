{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What a use of a variable gives the @forall@ of its type in Core: the
-- types it is given, and the evidence for each constraint it requires, or,
-- when it requires none, the levity of the value.
module Core.Tree.Instanciation where

import qualified Core.Evidence.Substitute as Evidence.Substitute
import qualified Core.Substitute as Substitute
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.Evidence (EvidenceF)
import qualified Core.Tree.Evidence as Evidence (EvidenceF (..))
import Core.Tree.Forall (ForallOver (..))
import Core.Tree.Type (TypeF)
import qualified Core.Tree.Type as Type
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Vector.Strict as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Data.Void (Void)
import qualified Semantic.Index.Evidence as Evidence (Index (..))
import qualified Semantic.Index.Evidence0 as Evidence0
import qualified Semantic.Index.Local as Local
import Semantic.Scope (Environment (..), Local)
import qualified Semantic.Scope as Scope
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Prelude hiding (null)

type Instanciation = InstanciationF Void Void

-- |
-- The types the @forall@ is given, and then how what has the type is used.
data InstanciationF logicalEvidence logicalType scope
  = !(Strict.Vector (TypeF logicalType scope)) ::<> !(StrategyF logicalEvidence logicalType scope)

infix 5 ::<>

instance (Show logicalEvidence, Show logicalType) => Show (InstanciationF logicalEvidence logicalType scope) where
  showsPrec d (parameters ::<> strategy) =
    showParen (d > 5) $ showsPrec 6 parameters . showString " ::<> " . showsPrec 6 strategy

instance
  (Show logicalEvidence, Show logicalType) =>
  Scope.Show (InstanciationF logicalEvidence logicalType)
  where
  showsPrec = showsPrec

instance Shift0.Functor (InstanciationF logicalEvidence logicalType) where
  map = Shift.mapDefault

instance Shift.Functor (InstanciationF logicalEvidence logicalType) where
  map category (parameters ::<> strategy) =
    fmap (Shift.map category) parameters ::<> Shift.map category strategy

instance
  (logicalEvidence ~ Void, logicalType ~ Void) =>
  Substitute.Functor (InstanciationF logicalEvidence logicalType)
  where
  map = Evidence.Substitute.mapDefault

instance Evidence.Substitute.Functor InstanciationF where
  map category (parameters ::<> strategy)
    | typeCategory <- Evidence.Substitute.typex category,
      typeCategory <- Type.Substitute.mapCategory Substitute.anyEvidence typeCategory =
        fmap (Type.Substitute.map typeCategory) parameters ::<> Evidence.Substitute.map category strategy

data StrategyF logicalEvidence logicalType scope
  = Instanciation !(Strict.Vector (EvidenceF logicalEvidence logicalType scope))
  | Mono
      { levity :: !(TypeF logicalType scope)
      }

-- The context is written out to be in the order of the one in the @hs-boot@
-- file, as in "Semantic.Tree.Scheme".
deriving instance
  (Show logicalEvidence, Show logicalType) =>
  Show (StrategyF logicalEvidence logicalType scope)

instance
  (Show logicalEvidence, Show logicalType) =>
  Scope.Show (StrategyF logicalEvidence logicalType)
  where
  showsPrec = showsPrec

instance Shift0.Functor (StrategyF logicalEvidence logicalType) where
  map = Shift.mapDefault

instance Shift.Functor (StrategyF logicalEvidence logicalType) where
  map category = \case
    Instanciation instanciation -> Instanciation (Shift.map category <$> instanciation)
    Mono {levity} -> Mono {levity = Shift.map category levity}

instance
  (logicalEvidence ~ Void, logicalType ~ Void) =>
  Substitute.Functor (StrategyF logicalEvidence logicalType)
  where
  map = Evidence.Substitute.mapDefault

instance Evidence.Substitute.Functor StrategyF where
  map category = \case
    Instanciation instanciation ->
      Instanciation (Evidence.Substitute.map category <$> instanciation)
    Mono {levity}
      | category <- Evidence.Substitute.typex category,
        category <- Type.Substitute.mapCategory Substitute.anyEvidence category ->
          Mono
            { levity = Type.Substitute.map category levity
            }

-- |
-- How what has the type is used, whatever types it is given.
strategy :: InstanciationF logicalEvidence logicalType scope -> StrategyF logicalEvidence logicalType scope
strategy (_ ::<> strategy) = strategy

monoLazy, monoStrict :: InstanciationF logicalEvidence logicalType scope
monoLazy = Strict.Vector.empty ::<> Mono {levity = Type.lazy}
monoStrict = Strict.Vector.empty ::<> Mono {levity = Type.strict}

monoLazyWith :: [TypeF logicalType scope] -> InstanciationF logicalEvidence logicalType scope
monoLazyWith parameters = Strict.Vector.fromList parameters ::<> Mono {levity = Type.lazy}

expand :: ForallOver typef logicalType scopes -> InstanciationF logicalEvidence logicalType (Local ':+ scopes)
expand ForallOver {parameters, constraints} = types ::<> strategy
  where
    types = Strict.Vector.fromList $ do
      i <- [0 .. length parameters - 1]
      [Type.Variable (Local.Local i)]
    strategy = case constraints of
      Constraints constraints _ -> Instanciation $ Strict.Vector.fromList $ do
        i <- [0 .. length constraints - 1]
        [ Evidence.Variable
            { variable = Evidence.Index (Evidence0.Assumed i),
              instanciation = monoStrict
            }
          ]
      Value {levity} -> Mono {levity = shift levity}
