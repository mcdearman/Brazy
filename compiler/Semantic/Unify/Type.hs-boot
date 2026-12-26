{-# LANGUAGE RoleAnnotations #-}

module Semantic.Unify.Type where

import Control.Monad.ST (ST)
import {-# SOURCE #-} Core.Tree.Forall (ForallOver)
import Core.Tree.Type (TypeF)
import qualified Data.Kind as Kind
import Data.Kind.Region (Region)
import {-# SOURCE #-} Semantic.Check.Context (Context)
import {-# SOURCE #-} Semantic.Check.Binding.Local (Equality)
import qualified Semantic.Check.Mask as Mask
import Semantic.Scope (Environment (..), Local)
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Semantic.Shift0 as Shift0
import Syntax.Position (Position)
import Prelude hiding (Functor)

type Type s scope = TypeF (Logical s scope) scope

type role Logical nominal nominal

type Logical :: Region -> Environment -> Kind.Type
data Logical s scopes

instance Shift0.Functor (Logical s)

type role Box nominal nominal

type Box :: Region -> Environment -> Kind.Type
data Box s scope

arrow :: Context s scope -> Position -> Type s scope -> Type s scope -> Type s scope -> ST s ()
shallow :: Type s scope -> ST s (Type s scope)
representation :: Context s scope -> Position -> Type s scope -> ST s (Type s scope)
fresh :: Type s scope -> ST s (Type s scope)
skolem :: Type s scope -> ST s (Type s scope)
freshes :: Strict.Vector (TypeF (Logical s scope) (Local ':+ scope)) -> ST s (Strict.Vector (Type s scope))
skolems :: Strict.Vector (TypeF (Logical s scope) (Local ':+ scope)) -> ST s (Strict.Vector (Type s scope))
sealed :: Context s scope -> Position -> [Type s scope] -> Type s scope -> ST s ()
mark :: Context s scope -> Position -> Mask.Erasure -> Type s scope -> ST s ()
unify :: Context s scope -> Position -> Type s scope -> Type s scope -> ST s ()
refine :: Context s scope -> Position -> Type s scope -> Type s scope -> ST s [Equality s scope]

refined :: Context s scope -> Position -> Type s scope -> Type s scope -> ST s ([Equality s scope], Bool)
absorb :: [Type s scope] -> Equality s scope -> ST s Bool
lowerEquality :: Equality s (scope' ':+ scope) -> Maybe (Equality s scope)
alike :: Type s scope -> Type s scope -> ST s Bool
identical :: Type s scope -> Type s scope -> ST s Bool
function :: Type s scope -> ST s (Maybe (ForallOver TypeF (Logical s scope) scope, Type s scope))
functionParts :: Type s scope -> ST s (Maybe (Type s scope, ForallOver TypeF (Logical s scope) scope, Type s scope))
quantified :: Type s scope -> ST s (Maybe (ForallOver TypeF (Logical s scope) scope))
unknown :: Type s scope -> ST s Bool
settle :: Type s scope -> ST s (Type s scope)
moved :: Type s (scope ':+ scopes) -> ST s (Maybe (Type s scopes))
unshift ::
  forall s scope scopes.
  Context s (scope ':+ scopes) ->
  Position ->
  Type s (scope ':+ scopes) ->
  ST s (Type s scopes)
