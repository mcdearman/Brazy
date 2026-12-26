{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The context the type checker carries: the bindings for the terms, type
-- variables and types in scope, what is known of type variables here, and
-- the order to default types in. It is built up as checking goes into
-- declarations, groups of definitions and binders, and answers lookups such
-- as the kind of a type or what a synonym stands for.
module Semantic.Check.Context where

import Control.Monad.ST (ST)
import qualified Semantic.Default as Default
import qualified Core.Builtin as Builtin
import qualified Core.Tree.Type as Core
import Core.Tree.TypeDeclaration (assumeData)
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Kind
import Data.Kind.Region (Region)
import Data.Functor.Identity (Identity)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Void (Void)
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import qualified Semantic.Check.Instanciate.Data as DataInstance
import qualified Semantic.Check.Monomorphic as Monomorphic
import Semantic.Check.Warning (Warning)
import Semantic.Check.Binding.Linear (Counted (..), Linearity)
import qualified Semantic.Check.Binding.Linear as Linearity
import Semantic.Check.Binding.Local (Equality (Expanding, Grouping, Late), LocalBinding, shiftEquality)
import qualified Semantic.Check.Binding.Local as LocalBinding
import Semantic.Check.Simple.Data as Simple.Data (instanciateMark)
import Semantic.Check.Binding.Term (TermBinding (..))
import qualified Semantic.Check.Binding.Term as TermBinding
import Semantic.Check.Binding.Type (TypeBinding (..))
import qualified Semantic.Check.Binding.Type as TypeBinding
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Link.Term as Term.Link (Link (..))
import qualified Semantic.Index.Link.Type as Type (Link)
import qualified Semantic.Index.Link.Type as Type.Link
import qualified Semantic.Index.Table.Local as Local
import qualified Semantic.Index.Table.Term as Term
import qualified Semantic.Index.Table.Type as Type (Map (..), Table (..), map, (!))
import qualified Semantic.Index.Table.Type as Type.Table
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Label.Binding.Type as Label (TypeBinding)
import qualified Semantic.Label.Context as Label (Context (..))
import Semantic.Layout (Group)
import qualified Semantic.Locality as Locality
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope (Declaration, Global, GroupTerm, GroupType)
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.Declaration as Declaration (Declaration (..))
import Semantic.Tree.Declarations (Declarations (..))
import qualified Semantic.Tree.Definition4 as Definition4 (Definition4 (..))
import Semantic.Tree.Module (Module (..))
import qualified Semantic.Tree.Synonym as Synonym (Synonym)
import qualified Semantic.Tree.Type as Type (Synonym (..))
import Semantic.Tree.TypeDeclaration (TypeDeclaration (TypeDeclaration, definition))
import qualified Semantic.Tree.TypeDefinition2 as TypeDefinition2
import qualified Semantic.Tree.TypeGroup as TypeGroup
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

type Context :: Region -> Environment -> Data.Kind.Type
data Context s scope = Context
  { termEnvironment :: !(Term.Table (TermBinding s) scope),
    localEnvironment :: !(Local.Table (LocalBinding s) scope),
    typeEnvironment :: !(Type.Table (TypeBinding s) scope),
    -- | What type variables are known to be here, from the matches on
    -- constructors that this is inside.
    equalities :: ![Equality s scope],
    -- | What a type that is never worked out may be taken to be, in order:
    -- see "Semantic.Default".
    defaulting :: ![Type2.Index scope],
    -- | Whether a definition with no signature may be made to require
    -- something of a type it is generalized over, as the Haskell report
    -- has it for functions. @NoConstrainedGeneralisation@ turns it off.
    generalising :: !Bool,
    -- | Where what is warned of is kept, for the whole program: see
    -- "Semantic.Check.Warning".
    warnings :: !(STRef s [Warning]),
    -- | What is done before a type variable of the top of the module is
    -- defaulted: every definition of the module is checked, that is not
    -- being checked already (see "Semantic.Check.Monomorphic").
    settling :: ST s (),
    -- | How the uses of linear names are counted here: see
    -- "Semantic.Check.Linear".
    linearity :: !(Linearity s scope)
  }

-- |
-- What is done before a type variable is defaulted, given the context of
-- the scope it was made in. One of the top of a module is one that a
-- definition there could not be generalized over: its uses in the module
-- are checked first (see "Semantic.Check.Monomorphic").
settle :: Context s scope -> ST s ()
settle Context {localEnvironment, settling} = case localEnvironment of
  Local.Global -> settling
  _ -> pure ()

-- |
-- The types to default to, from inside a scope that the context goes into.
shiftDefaulting :: [Type2.Index scope] -> [Type2.Index (scope' ':+ scope)]
shiftDefaulting = map Shift0.shift

typeEnvironment_ = typeEnvironment

-- |
-- Where a definition that is put off leaves its checking: the definition it
-- is inside, the nearest, goes through what was left when it has checked
-- everything else of itself.
--
-- A definition is put off when what it is cannot be told from itself but
-- can from how it is used: one that takes apart a value of an indexed type
-- has to know what type that is, and what type it is to give back.
postponed :: Context s scope -> Maybe (STRef s [ST s ()])
postponed Context {equalities} = case [waiting | Late waiting <- equalities] of
  waiting : _ -> Just waiting
  [] -> Nothing

-- |
-- Check something that definitions inside it may be put off to the end of.
postponing :: Context s scope -> (Context s scope -> ST s a) -> ST s a
postponing Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity} check = do
  waiting <- newSTRef []
  result <-
    check
      Context
        { termEnvironment,
          localEnvironment,
          typeEnvironment,
          equalities = Late waiting : equalities,
          defaulting,
          generalising,
          warnings,
          settling,
          linearity
        }
  let finish =
        readSTRef waiting >>= \case
          [] -> pure ()
          left -> do
            writeSTRef waiting []
            sequence_ left
            finish
  finish
  pure result

instance Shift0.ContraFunctor (Context s) where
  contramap category context = case category of
    Shift0.Id -> context
    after Shift0.:. before -> Shift0.contramap before (Shift0.contramap after context)
    Shift0.Shift -> outward context

-- |
-- The context one scope further out.
outward :: Context s (scope ':+ scopes) -> Context s scopes
outward Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity} =
    Context
      { termEnvironment = Shift0.unshift termEnvironment,
        localEnvironment = Shift0.unshift localEnvironment,
        typeEnvironment = Shift0.unshift typeEnvironment,
        -- What is known here is known further out as far as it can be
        -- said there.
        equalities = mapMaybe Unify.lowerEquality equalities,
        -- They are types of the module's, which are there further out too.
        defaulting = map (fromMaybe (error "bad default") . Type2.partialUnshift Nothing) defaulting,
        generalising,
        warnings,
        settling,
        linearity = Linearity.outward linearity
      }

globalBindings ::
  forall s.
  -- | Where what is warned of is kept.
  STRef s [Warning] ->
  -- | For each module, what its declarations share.
  Vector (Monomorphic.Shared s) ->
  -- | For each module, the names for types as they were written.
  Vector (Vector (Maybe (Synonym.Synonym Resolve Scope.Global))) ->
  Vector (Module (ST s) Group Check Scope.Global) ->
  Context s Scope.Global
globalBindings warnings shared sources modules =
  Context
    { termEnvironment = Term.Global $ Vector.zipWith termBindings shared modules,
      localEnvironment = Local.Global,
      typeEnvironment = Type.Global $ Vector.zipWith typeBindings sources modules,
      equalities = [],
      defaulting = Default.standard,
      generalising = True,
      warnings,
      settling = pure (),
      linearity = Linearity.start False
    }
  where
    -- A definition of a group that is being solved is seen at the type it
    -- is being solved at.
    termBindings :: Monomorphic.Shared s -> Module (ST s) Group Check Scope.Global -> Vector (TermBinding s Scope.Global)
    termBindings shared Module {declarations = Declarations {terms}} =
      Vector.imap (termBinding shared) terms
    termBinding ::
      Monomorphic.Shared s ->
      Int ->
      Declaration.Declaration Identity Void Locality.Global (ST s) Group Check Scope.Global ->
      TermBinding s Scope.Global
    termBinding shared index declaration = case Declaration.definition declaration of
      Definition4.Group _ -> TermBinding.showing (Monomorphic.shown shared index 0) declaration
      Definition4.Link (Term.Link.Global _ first) place -> TermBinding.showing (Monomorphic.shown shared first place) declaration
      _ -> TermBinding.global declaration
    typeBindings
      written
      Module {declarations = Declarations {types, typeExtras, dataInstances, classInstances}} =
        Vector.zipWith5 (TypeBinding.global lookup) types typeExtras dataInstances classInstances written
    lookup ::
      Type.Link Locality.Global ->
      ST s (TypeGroup.Set Locality.Global Check Scope.Global)
    lookup (Type.Link.Global global local)
      | Module {declarations = Declarations {types}} <- modules Vector.! global,
        TypeDeclaration {definition = TypeDefinition2.Group group} <- types Vector.! local =
          do
            _ TypeGroup.:::: set <- group
            pure set
      | otherwise = error "bad lookup"

localBindings ::
  forall s scope.
  -- | The names for types as they were written.
  Vector (Maybe (Synonym.Synonym Resolve (Scope.Declaration ':+ scope))) ->
  -- | How the uses of each term are counted, if they are (see
  -- "Semantic.Check.Linear").
  Vector (Maybe (Counted s scope)) ->
  Context s scope ->
  Declarations
    (Unify.Solve s)
    (Unify.Logical s (Scope.Declaration ':+ scope))
    Locality.Local
    (ST s)
    Group
    Check
    (Scope.Declaration ':+ scope) ->
  Context s (Scope.Declaration ':+ scope)
localBindings
  sources
  counted
  Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity}
  Declarations {terms, types, typeExtras, dataInstances, classInstances} =
    Context
      { termEnvironment = Term.Declaration termBindings termEnvironment,
        localEnvironment = Local.Declaration localEnvironment,
        typeEnvironment = Type.Declaration typeBindings typeEnvironment,
        equalities = shiftEquality <$> equalities,
        defaulting = shiftDefaulting defaulting,
        generalising,
        warnings,
        settling,
        linearity =
          (Linearity.shift linearity)
            { Linearity.active = [use | Just Counted {use} <- Vector.toList counted] ++ Linearity.active linearity
            }
      }
    where
      termBindings = Vector.zipWith (\counted term -> (TermBinding.local term) {TermBinding.counted = Shift0.shift <$> counted}) counted terms
      typeBindings = Vector.zipWith5 (TypeBinding.local lookup) types typeExtras dataInstances classInstances sources
      lookup ::
        Type.Link Locality.Local ->
        ST s (TypeGroup.Set Locality.Local Check (Scope.Declaration ':+ scope))
      lookup (Type.Link.Declaration index) = case types Vector.! index of
        TypeDeclaration {definition = TypeDefinition2.Group group} -> do
          _ TypeGroup.:::: set <- group
          pure set
        _ -> error "bad lookup"

groupTermBindings ::
  ST s () ->
  Vector (Unify.Type s scope) ->
  Context s scope ->
  Context s (Scope.GroupTerm ':+ scope)
groupTermBindings used declarations Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity} =
  Context
    { termEnvironment = Term.GroupTerm termBindings termEnvironment,
      localEnvironment = Local.GroupTerm localEnvironment,
      typeEnvironment = Type.GroupTerm typeEnvironment,
      equalities = shiftEquality <$> equalities,
      defaulting = shiftDefaulting defaulting,
      generalising,
      warnings,
      settling,
      linearity = Linearity.shift linearity
    }
  where
    termBindings = TermBinding.group used <$> declarations

groupTypeBindings ::
  -- | What each of the types is called from outside them.
  Vector (Type2.Index scope) ->
  Vector Position ->
  Vector (Label.TypeBinding scope') ->
  Vector (Unify.Type s scope) ->
  Context s scope ->
  Context s (Scope.GroupType ':+ scope)
groupTypeBindings
  outside
  positions
  labels
  declarations
  Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity} =
    Context
      { termEnvironment = Term.GroupType termEnvironment,
        localEnvironment = Local.GroupType localEnvironment,
        typeEnvironment = Type.GroupType typeBindings typeEnvironment,
        equalities = shiftEquality <$> (Grouping (zip (Vector.toList outside) (Vector.toList declarations)) : equalities),
        defaulting = shiftDefaulting defaulting,
        generalising,
        warnings,
        settling,
        linearity = Linearity.shift linearity
      }
  where
    typeBindings = Vector.zipWith3 TypeBinding.group positions labels declarations

label :: Context s scope -> Label.Context scope
label Context {termEnvironment, localEnvironment, typeEnvironment} =
  Label.Context
    { terms = Term.map (error "term names are used in errors") termEnvironment,
      locals = Local.map (Local.Map LocalBinding.label) localEnvironment,
      types = Type.map (Type.Map TypeBinding.label) typeEnvironment
    }

-- |
-- A name for a type as it was written, if this is inside types that are
-- checked together: there the name is looked into, since what it was found
-- to be may wait for those types.
lookupSource :: Context s scope -> Type2.Index scope -> Maybe (Synonym.Synonym Resolve scope)
lookupSource Context {typeEnvironment, equalities} (Type2.Index index)
  | not (null [() | Grouping _ <- equalities]),
    TypeBinding {source} <- typeEnvironment Type.! index =
      source
lookupSource _ _ = Nothing

-- |
-- The kind a type has so far, if it is one of the types that are being
-- checked together here and this is how it is called from outside them.
grouped :: Context s scope -> Type2.Index scope -> Maybe (Unify.Type s scope)
grouped Context {equalities} index =
  case [kind | Grouping members <- equalities, (member, kind) <- members, member == index] of
    kind : _ -> Just kind
    [] -> Nothing

-- |
-- Whether this is inside what a name for a type stands for.
expanding :: Context s scope -> Type2.Index scope -> Bool
expanding Context {equalities} index = index `elem` [inside | Expanding inside <- equalities]

lookupSynonym :: Context s scope -> Type2.Index scope -> ST s (Type.Synonym Check scope)
lookupSynonym Context {typeEnvironment} (Type2.Index index) = do
  let TypeBinding {synonym} = typeEnvironment Type.! index
  synonym
lookupSynonym _ _ = pure Type.NoSynonym

lookupKind ::
  Position ->
  Context s scope ->
  Type2.Index scope ->
  ST s (Core.TypeF (Unify.Logical s scope) scope)
lookupKind position context@Context {typeEnvironment} index = do
  let indexType index =
        case typeEnvironment Type.Table.! index of
          TypeBinding {kind} -> do
            kind <- kind
            case kind of
              TypeBinding.Rigid kind -> pure $ Type.Substitute.logical kind
              TypeBinding.Wobbly wobbly -> pure wobbly
      indexLift constructor@Constructor.Index {typeIndex} = do
        datax <- do
          let get index = assumeData <$> TypeBinding.content (typeEnvironment Type.! index)
          datax <- Builtin.index pure get typeIndex
          Simple.Data.instanciateMark context position datax
        pure $ DataInstance.constructorFunction datax constructor
  Builtin.kind (pure . Type.Substitute.logical) indexType indexLift index
