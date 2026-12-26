{-# LANGUAGE RoleAnnotations #-}

module Core.Tree.Forall where

import {-# SOURCE #-} Core.Tree.Type (TypeF)
import qualified Core.Type.Show as Core
import qualified Core.Type.Substitute as Type.Substitute
import Data.Kind (Type)
import Data.Void (Void)
import Semantic.Scope (Environment)
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import {-# SOURCE #-} qualified Semantic.Tree.Scheme as Solved

type Forall = ForallOver TypeF Void

type role ForallOver representational nominal nominal

type ForallOver :: (Type -> Environment -> Type) -> Type -> Environment -> Type
data ForallOver typef logical scope

instance (Show logical, Core.Show typef) => Scope.Show (ForallOver typef logical)

instance (Shift.Functor (typef logical)) => Shift0.Functor (ForallOver typef logical)

instance (Shift.Functor (typef logical)) => Shift.Functor (ForallOver typef logical)

instance (Show logical, Core.Show typef) => Show (ForallOver typef logical scope)

instance (Type.Substitute.Functor typex) => Type.Substitute.Functor (ForallOver typex)

logicals :: ForallOver TypeF logical scope -> [logical]

equal :: (Eq logical) => ForallOver TypeF logical scope -> ForallOver TypeF logical scope -> Bool

function :: TypeF Void scope -> ForallOver TypeF Void scope -> TypeF Void scope -> TypeF Void scope

quantified :: ForallOver TypeF Void scope -> TypeF Void scope

strictFunction :: TypeF logical scope -> TypeF logical scope -> TypeF logical scope -> TypeF logical scope

simplify :: Solved.Scheme position Check scope -> Forall scope
