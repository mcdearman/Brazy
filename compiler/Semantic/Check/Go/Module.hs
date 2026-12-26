-- |
-- Checking a whole program: the declarations of every module go in one
-- table of cells tied together (see "Graph.Topological"), so a declaration
-- is checked when something first needs it, whatever module it is in. Each
-- module's @default@ declaration says what its types that are never worked
-- out may be taken to be.
module Semantic.Check.Go.Module (Module (..), check) where

import qualified Semantic.Check.Binding.Linear as Linearity
import Control.Monad.ST (ST)
import Data.Functor.Identity (Identity)
import qualified Data.Map as Map
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import Data.Void (Void)
import Data.STRef (STRef)
import Graph.Topological (CollectingWith (..), loebCollectingWith)
import qualified Graph.Topological as Topological
import Semantic.Check.Context (Context (..), globalBindings)
import qualified Semantic.Default as Default
import qualified Semantic.Check.Go.Declarations as Declarations
import Semantic.Check.Go.Definition4 (Solve (monomorphic), now)
import qualified Semantic.Check.Monomorphic as Monomorphic
import Semantic.Check.Warning (Warning)
import Semantic.Functor2 (Proper (..))
import qualified Semantic.Index.Link.Term as Term
import qualified Semantic.Index.Link.Type as Link.Type
import qualified Semantic.Index.Type2 as Type2
import Semantic.Layout (Group)
import qualified Semantic.Locality as Locality
import Semantic.Scope (Global)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Declaration (Declaration (..))
import Semantic.Tree.Definition4 (Annotation (Annotated), Definition4 (..))
import Semantic.Tree.Declarations (Declarations (..))
import Semantic.Tree.Instance (Instance)
import Semantic.Tree.Module (Module (..), ModuleSet (..))
import Semantic.Tree.TypeDeclaration (TypeDeclaration)
import qualified Semantic.Tree.TypeDeclaration as TypeDeclaration (source)
import Prelude hiding (Functor)

lookupTerm ::
  Proper ModuleSet Group Check Global (ST s) ->
  Term.Link Locality.Global ->
  Declaration Identity Void Locality.Global (ST s) Group Check Global
lookupTerm (Proper (ModuleSet modules)) (Term.Global global local) =
  case modules Vector.! global of
    Module {declarations = Declarations {terms}} -> terms Vector.! local

lookupType ::
  Proper ModuleSet Group Check Global (ST s) ->
  Link.Type.Link Locality.Global ->
  TypeDeclaration Locality.Global (ST s) Group Check Global
lookupType (Proper (ModuleSet modules)) (Link.Type.Global global local) =
  case modules Vector.! global of
    Module {declarations = Declarations {types}} -> types Vector.! local

lookupDataInstance ::
  Int ->
  Proper ModuleSet Group Check Global (ST s) ->
  Int ->
  Type2.Index Global ->
  Instance Identity (ST s) Group Check Global
lookupDataInstance global (Proper (ModuleSet modules)) local index =
  case modules Vector.! global of
    Module {declarations = Declarations {dataInstances}} -> dataInstances Vector.! local Map.! index

lookupClassInstance ::
  Int ->
  Proper ModuleSet Group Check Global (ST s) ->
  Int ->
  Type2.Index Global ->
  Instance Identity (ST s) Group Check Global
lookupClassInstance global (Proper (ModuleSet modules)) local index =
  case modules Vector.! global of
    Module {declarations = Declarations {classInstances}} -> classInstances Vector.! local Map.! index

globals ::
  Vector (Monomorphic.Shared s) ->
  STRef s [Warning] ->
  Vector (Module Identity Group Resolve Global) ->
  Proper ModuleSet Group Check Global (ST s) ->
  Context s Global
globals shared warnings written (Proper (ModuleSet modules)) = globalBindings warnings shared (sources <$> written) modules
  where
    sources Module {declarations = Declarations {types}} = TypeDeclaration.source <$> types

checkModule ::
  Vector (Monomorphic.Shared s) ->
  STRef s [Warning] ->
  Vector (Module Identity Group Resolve Global) ->
  Int ->
  Module Identity Group Resolve Global ->
  Module (Topological.Formula (Proper ModuleSet Group Check Global) s) Group Check Global
checkModule shared warnings written global Module {name, declarations, defaultDeclaration, generalisesConstraints, countsLinearity, inlineFunctions} =
  Module
    { name,
      defaultDeclaration,
      generalisesConstraints,
      countsLinearity,
      inlineFunctions,
      declarations =
        Declarations.checkImpl
          Link.Type.unglobal
          (Term.Global global)
          (Link.Type.Global global)
          now {monomorphic = Just (Monomorphic.at (shared Vector.! global))}
          lookupTerm
          lookupType
          (lookupDataInstance global)
          (lookupClassInstance global)
          context
          (const context)
          declarations
    }

      where
        context set = (globals shared warnings written set) {defaulting = listed, generalising = generalisesConstraints, settling = settleModule (shared Vector.! global) global set, linearity = Linearity.start countsLinearity}
        -- The types the module's default declaration lists, or the
        -- report's when it has none.
        listed = case defaultDeclaration of
          Nothing -> Default.standard
          Just (_, types) -> types

-- |
-- What is done before a type variable of the top of a module is
-- defaulted: every definition of the module is checked that is not being
-- checked already (see "Semantic.Check.Monomorphic").
settleModule :: forall s. Monomorphic.Shared s -> Int -> Proper ModuleSet Group Check Global (ST s) -> ST s ()
settleModule shared global (Proper (ModuleSet modules)) = case modules Vector.! global of
  Module {declarations = Declarations {terms}} ->
    Monomorphic.settle shared (concat (Vector.toList (Vector.imap definition terms)))
  where
    definition :: Int -> Declaration Identity Void Locality.Global (ST s) Group Check Global -> [(Int, ST s ())]
    definition index Declaration {definition = checked} = case checked of
      Annotated _ ::: body -> [(index, () <$ body)]
      Group group -> [(index, () <$ group)]
      Link {} -> []

-- |
-- What the declarations at the top of each module share.
newtype Shared s = Shared (Vector (Monomorphic.Shared s))

-- |
-- The modules checked, and what checking them warns of. What is warned of
-- is known once every declaration has been checked, so it is to be looked
-- at after the modules are.
check :: Vector (Module Identity Group Resolve Global) -> (Vector (Module Identity Group Check Global), [Warning])
check modules =
  (Vector.map listable (runModuleSet (runProper checked)), warnings)
  where
    (checked, warnings) =
      loebCollectingWith (Shared <$> Vector.replicateM (length modules) Monomorphic.new) $ CollectingWith $ \(Shared shared) collected ->
        Proper $ ModuleSet $ Vector.imap (checkModule shared collected modules) modules
    -- What a default declaration lists is known to be types it can list
    -- once the module is checked, whether or not anything is taken to be
    -- one. It cannot be looked at while modules are resolved: what the
    -- names in it are is what is being worked out then.
    listable modulex@Module {defaultDeclaration} = case defaultDeclaration of
      Just (_, types) -> foldr seq () types `seq` modulex
      Nothing -> modulex
