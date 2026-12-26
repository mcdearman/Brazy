-- |
-- A module: its name, its declarations, and what its @default@ declaration
-- lists. 'connect' puts the definitions of all of a program's modules that
-- have no signature into binding groups, which may reach across modules,
-- and 'seperate' takes them out again once they are checked.
module Semantic.Tree.Module where

import Data.Functor.Identity (Identity (..))
import Data.Maybe (fromJust)
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import Data.Void (Void)
import Graph.StronglyConnected (Index (..), tarjan)
import Semantic.Functor2 (Traversable2 (..))
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Group.Functor.Term.Declarations as Functor.Term (indexes)
import qualified Semantic.Group.Functor.Term.ModuleSet as Functor.Term (ModuleSet (..), (!))
import qualified Semantic.Group.Functor.Type.Declarations as Functor.Type (indexes)
import qualified Semantic.Group.Functor.Type.ModuleSet as Functor.Type (ModuleSet (..), (!))
import qualified Semantic.Index.Link.Term as Term
import qualified Semantic.Index.Link.Type as Type
import qualified Semantic.Index.Table.Local as Local.Table
import qualified Semantic.Index.Table.Term as Table.Term
import qualified Semantic.Index.Table.Type as Table.Type
import qualified Semantic.Label.Context as Label (Context (Context))
import qualified Semantic.Label.Context as Label.Context
import Semantic.Layout (Group, Normal)
import qualified Semantic.Locality as Locality
import Semantic.Scope (Global)
import qualified Semantic.Scope as Scope
import Semantic.Stage (Check, Resolve)
import Syntax.Position (Position)
import Semantic.Tree.Combinators.Implicit (Implicit)
import Semantic.Tree.Declaration (Declaration (Declaration))
import qualified Semantic.Tree.Declaration as Declaration
import Semantic.Tree.Declarations (Declarations (..))
import qualified Semantic.Tree.Declarations as Declarations
import qualified Semantic.Tree.Definition4 as Definition4
import qualified Semantic.Tree.Group as Group
import Semantic.Tree.TypeDeclaration (TypeDeclaration (..))
import qualified Semantic.Tree.TypeDeclaration as TypeDeclaration
import qualified Semantic.Tree.TypeDefinition2 as TypeDefinition2
import qualified Semantic.Tree.TypeGroup as TypeGroup
import Syntax.Variable (FullQualifiers, Variable, toQualifiers)

data Module loeb layout stage scope = Module
  { name :: !FullQualifiers,
    declarations :: Declarations Identity Void Locality.Global loeb layout stage scope,
    -- | What the module's default declaration lists, with where it is.
    defaultDeclaration :: Maybe (Position, [Type2.Index scope]),
    -- | Whether a definition with no signature that requires something of
    -- a type may be generalized over it: see @ConstrainedGeneralisation@.
    generalisesConstraints :: !Bool,
    -- | Whether linear names are counted, where @LinearTypes@ is on: see
    -- "Semantic.Check.Linear".
    countsLinearity :: !Bool,
    -- | The functions of the module that are declared inline, each with
    -- where it is declared so.
    inlineFunctions :: [(Position, Variable)]
  }
  deriving (Show)

instance Traversable2 Module where
  traverse2 f Module {name, declarations, defaultDeclaration, generalisesConstraints, countsLinearity, inlineFunctions} =
    modulex <$> traverse2 f declarations
    where
      modulex declarations = Module {name, declarations, defaultDeclaration, generalisesConstraints, countsLinearity, inlineFunctions}

labelContext :: Vector (Module Identity Normal Resolve Global) -> Label.Context Global
labelContext modules =
  Label.Context
    { terms = Table.Term.Global $ labelTerms modules,
      locals = Local.Table.Global,
      types = Table.Type.Global $ labelTypes modules
    }
  where
    labelTerms = fmap $ \Module {name, declarations = Declarations {terms}} ->
      Declaration.labelBinding (toQualifiers name) <$> terms
    labelTypes = fmap $ \Module {name, declarations = Declarations {types}} ->
      TypeDeclaration.labelBinding (toQualifiers name) <$> types

connect :: Vector (Module Identity Normal Resolve Global) -> Vector (Module Identity Group Resolve Global)
connect modules = Vector.imap go modules
  where
    go index Module {name, declarations, defaultDeclaration, generalisesConstraints, countsLinearity, inlineFunctions} =
      Module
        { name,
          defaultDeclaration,
          generalisesConstraints,
          countsLinearity,
          inlineFunctions,
          declarations =
            Declarations.group
              (toQualifiers name)
              Term.global
              Type.global
              indexTerm'
              indexType'
              termGroup
              typeGroup
              declarations
        }
      where
        termGroup = termGroups Vector.! index
        typeGroup = typeGroups Vector.! index
    Functor.Term.ModuleSet termGroups =
      tarjan
        Index {(!) = (Functor.Term.!)}
        (map Term.global . freeTerm . indexTerm)
        termIndexes
    Functor.Type.ModuleSet typeGroups =
      tarjan
        Index {(!) = (Functor.Type.!)}
        (map Type.global . through . freeType . indexType)
        typeIndexes

    freeTerm = foldMap Declaration.groupFree
    freeType = foldMap TypeDeclaration.groupFree
    -- A type that is defined by way of a name for a type is defined by way
    -- of whatever the name is, and that may be the type itself: then the
    -- two are checked together.
    through = go []
      where
        go _ [] = []
        go seen (index : rest)
          | Type.global index `elem` seen = go seen rest
          | Type.Global global local <- Type.global index,
            Module {declarations = Declarations {types}} <- modules Vector.! global,
            Just named <- TypeDeclaration.synonymFree (types Vector.! local) =
              index : go (Type.global index : seen) (named ++ rest)
          | otherwise = index : go (Type.global index : seen) rest

    termIndexes = Functor.Term.ModuleSet $ Vector.generate (length modules) termIndex
    termIndex index =
      Functor.Term.indexes
        (Term.Global index)
        (declarations $ modules Vector.! index)
    typeIndexes = Functor.Type.ModuleSet $ Vector.generate (length modules) typeIndex
    typeIndex index =
      Functor.Type.indexes
        (Type.Global index)
        (declarations $ modules Vector.! index)
    indexTerm' = fromJust . indexTerm
    indexType' = fromJust . indexType
    indexTerm :: Term.Link Locality.Global -> Maybe (Declaration.Groupable Scope.Global)
    indexTerm
      (Term.Global global local)
        | Module {declarations = Declarations {terms}} <- modules Vector.! global =
            Declaration.groupable (terms Vector.! local)
    indexType :: Type.Link Locality.Global -> Maybe (TypeDeclaration.Groupable Scope.Global)
    indexType (Type.Global global local)
      | Module {declarations = Declarations {types}} <- modules Vector.! global =
          TypeDeclaration.groupable (types Vector.! local)

seperate :: Vector (Module Identity Group Check Global) -> Vector (Module Identity Normal Check Global)
seperate modules = go <$> modules
  where
    go Module {name, declarations, defaultDeclaration, generalisesConstraints, countsLinearity, inlineFunctions} =
      Module
        { name,
          defaultDeclaration,
          generalisesConstraints,
          countsLinearity,
          inlineFunctions,
          declarations =
            Declarations.ungroup
              Term.unglobal
              Type.unglobal
              lookupTerm
              lookupType
              declarations
        }
    lookupTerm :: Term.Link Locality.Global -> Implicit (Group.Set Locality.Global) Group Check Global
    lookupTerm = \case
      Term.Global global local
        | Module {declarations = Declarations {terms}} <- modules Vector.! global,
          Declaration {definition} <- terms Vector.! local,
          Definition4.Group (Identity (_ Group.:::: Identity set)) <- definition ->
            set
      _ -> error "bad term lookup"
    lookupType :: Type.Link Locality.Global -> TypeGroup.Set Locality.Global Check Global
    lookupType = \case
      Type.Global global local
        | Module {declarations = Declarations {types}} <- modules Vector.! global,
          TypeDeclaration {definition} <- types Vector.! local,
          TypeDefinition2.Group (Identity (_ TypeGroup.:::: set)) <- definition ->
            set
      _ -> error "bad type lookup"

newtype ModuleSet loeb layout stage scope = ModuleSet {runModuleSet :: Vector (Module loeb layout stage scope)}

instance Traversable2 ModuleSet where
  traverse2 f (ModuleSet program) = ModuleSet <$> traverse (traverse2 f) program

{-# UnorderedRecords Module #-}
