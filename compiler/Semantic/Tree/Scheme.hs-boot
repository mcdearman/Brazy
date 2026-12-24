{-# LANGUAGE RoleAnnotations #-}

module Semantic.Tree.Scheme where

import Data.Kind (Type)
import Semantic.FreeVariables (FreeTypeVariables)
import Semantic.Scope (Environment)
import qualified Semantic.Shift as Shift
import Semantic.Stage (IsResolve, Stage)

type role Scheme representational nominal nominal

type Scheme :: Type -> Stage -> Environment -> Type
data Scheme position stage scope

instance (Show position) => Show (Scheme position stage scope)

instance (Eq position, IsResolve stage) => Eq (Scheme position stage scope)

instance Shift.Functor (Scheme position stage)

instance FreeTypeVariables (Scheme position)

anonymize :: Scheme position stage scope -> Scheme () stage scope
