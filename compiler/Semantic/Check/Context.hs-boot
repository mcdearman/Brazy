{-# LANGUAGE RoleAnnotations #-}

module Semantic.Check.Context where

import Control.Monad.ST (ST)
import qualified Data.Kind as Kind
import Data.Kind.Region (Region)
import {-# SOURCE #-} Semantic.Check.Binding.Type (TypeBinding)
import qualified Semantic.Index.Table.Type as Type
import Semantic.Scope (Environment)
import qualified Semantic.Shift0 as Shift0

type role Context nominal nominal

type Context :: Region -> Environment -> Kind.Type
data Context s scope

instance Shift0.ContraFunctor (Context s)

typeEnvironment_ :: Context s scope -> Type.Table (TypeBinding s) scope

settle :: Context s scope -> ST s ()
