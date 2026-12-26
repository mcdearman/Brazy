{-# LANGUAGE RoleAnnotations #-}

module Semantic.Check.Binding.Local where

import qualified Data.Kind as Kind
import Data.Kind.Region (Region)
import Semantic.Scope (Environment)

type role Equality nominal nominal

type Equality :: Region -> Environment -> Kind.Type
data Equality s scope
