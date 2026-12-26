{-# LANGUAGE RoleAnnotations #-}

module Semantic.Check.Temporary.Scheme where

import Control.Monad.ST (ST)
import qualified Data.Kind as Kind
import Data.Kind.Region (Region)
import Semantic.Check.Context (Context)
import Semantic.Scope (Environment)
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.Scheme as Semantic (Scheme)
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

type role Scheme nominal nominal

type Scheme :: Region -> Environment -> Kind.Type
data Scheme s scope

check :: Context s scope -> Semantic.Scheme Position Resolve scope -> ST s (Scheme s scope)

boxed :: Context s scope -> Scheme s scope -> ST s ()

solve :: Context s scope -> Scheme s scope -> Unify.Solve s (Semantic.Scheme Position Check scope)
