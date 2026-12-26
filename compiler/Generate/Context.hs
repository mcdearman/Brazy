{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The context "Sequent.FromCore" translates Core into the sequent IR in:
-- what each term, piece of evidence and type in scope is called, which
-- terms and constructor fields are strict, and a supply of fresh names. It
-- starts from a "Generate.Precontext" and grows as binders are entered.
module Generate.Context where

import Control.Monad.ST (ST)
import qualified Core.Index.Table.Term as Term (Table (..), (!))
import Core.Representation (Representation (Boxed))
import qualified Data.Map as Map
import qualified Data.Vector as Vector
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import Data.Text (Text)
import Data.Vector (Vector)
import qualified Generate.Binding.Evidence as Evidence (Binding (..))
import qualified Generate.Binding.Term as Term (Binding (..), binding)
import qualified Generate.Binding.Term as Term.Binding
import qualified Generate.Binding.Type as Type (Binding (..))
import Generate.GlobalType (GlobalType (GlobalType))
import qualified Generate.GlobalType as GlobalType
import Generate.LocalType (LocalType (LocalType))
import qualified Generate.LocalType as LocalType
import qualified Generate.Mangle as Mangle
import Generate.Precontext (Precontext (Precontext))
import qualified Generate.Precontext as Precontext
import Generate.Variable (Variable (..))
import qualified Semantic.Index.Evidence0 as Evidence0 (Index)
import qualified Semantic.Index.Table.Evidence0 as Evidence0 (Table (..), (!))
import qualified Semantic.Index.Table.Type as Type (Table (..), (!))
import qualified Semantic.Index.Term as Term (Index)
import qualified Semantic.Index.Type as Type (Index)
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope

data Context s scope = Context
  { terms :: !(Term.Table Term.Binding scope),
    evidence :: !(Evidence0.Table Evidence.Binding scope),
    types :: !(Type.Table Type.Binding scope),
    unique :: !(STRef s [Text])
  }

start :: Precontext -> ST s (Context s Scope.Global)
start Precontext {terms, kept, types} = do
  unique <- newSTRef Mangle.unique
  let globalType GlobalType {classInstances, dataInstances, layout} =
        Type.Binding
          { classInstances = Global <$> classInstances,
            dataInstances = Global <$> dataInstances,
            layout
          }
      term Boxed name = Term.binding (Global name)
      term representation global = Term.Constant {representation, global}
  pure
    Context
      { terms = Term.Global (Vector.zipWith (Vector.zipWith term) kept terms),
        evidence = Evidence0.Global,
        types = Type.Global (fmap globalType <$> types),
        unique
      }

fresh :: Context s scope -> ST s Text
fresh Context {unique} = do
  list <- readSTRef unique
  writeSTRef unique $! tail list
  pure $ head list

-- |
-- The terms of a @let@, each as it is kept and whether it is held evaluated,
-- and its instances.
localBindings ::
  Vector (Term.Binding (Scope.Declaration ':+ scope)) ->
  Vector (LocalType (Scope.Declaration ':+ scope)) ->
  Context s scope ->
  Context s (Scope.Declaration ':+ scope)
localBindings names instances Context {terms, evidence, types, unique} =
  Context
    { terms = Term.Declaration names terms,
      evidence = Evidence0.Declaration evidence,
      types = Type.Declaration (go <$> instances) types,
      unique
    }
  where
    go LocalType {classInstances, dataInstances, layout} =
      Type.Binding
        { classInstances = Map.map Local classInstances,
          dataInstances = Map.map Local dataInstances,
          layout
        }

singleBinding :: Text -> Context s scope -> Context s (Scope.SimpleDeclaration ':+ scope)
singleBinding name = single Term.Binding {name = Local name, strict = False, delayed = True}

-- |
-- One more name in scope, for what is always a value: a strict parameter.
strictBinding :: Text -> Context s scope -> Context s (Scope.SimpleDeclaration ':+ scope)
strictBinding name = single Term.Binding {name = Local name, strict = True, delayed = False}

-- |
-- One more name in scope, for a value kept in any way.
single :: Term.Binding (Scope.SimpleDeclaration ':+ scope) -> Context s scope -> Context s (Scope.SimpleDeclaration ':+ scope)
single binding Context {terms, evidence, types, unique} =
  Context
    { terms = Term.SimpleDeclaration binding terms,
      evidence = Evidence0.SimpleDeclaration evidence,
      types = Type.SimpleDeclaration types,
      unique
    }

patternBindings ::
  [Term.Binding (Scope.SimplePattern ':+ scope)] ->
  Context s scope ->
  Context s (Scope.SimplePattern ':+ scope)
patternBindings patterns Context {terms, evidence, types, unique} =
  Context
    { terms = Term.SimplePattern (Vector.fromList patterns) terms,
      evidence = Evidence0.SimplePattern evidence,
      types = Type.SimplePattern types,
      unique
    }

evidenceBindings ::
  Vector Text ->
  Context s scope ->
  Context s (Scope.Local ':+ scope)
evidenceBindings names Context {terms, evidence, types, unique} =
  Context
    { terms = Term.Local terms,
      evidence = Evidence0.Assumed (Evidence.Binding <$> names) evidence,
      types = Type.Local types,
      unique
    }

(!-) :: Context s scope -> Term.Index scope -> Term.Binding scope
Context {terms} !- index = terms Term.! index

(!=.) :: Context s scope -> Type.Index scope -> Type.Binding scope
Context {types} !=. index = types Type.! index

(!~) :: Context s scope -> Evidence0.Index scope -> Evidence.Binding scope
Context {evidence} !~ index = evidence Evidence0.! index
