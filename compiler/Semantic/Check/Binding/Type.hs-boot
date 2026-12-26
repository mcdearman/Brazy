{-# LANGUAGE RoleAnnotations #-}

module Semantic.Check.Binding.Type where

import Data.Kind (Type)
import Data.Kind.Region (Region)
import Semantic.Scope (Environment)

type role TypeBinding nominal nominal

type TypeBinding :: Region -> Environment -> Type
data TypeBinding s scope
