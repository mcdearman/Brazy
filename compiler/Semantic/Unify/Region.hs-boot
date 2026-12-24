module Semantic.Unify.Region where

import Control.Monad.ST (ST)
import {-# SOURCE #-} Semantic.Check.Context (Context)
import {-# SOURCE #-} Semantic.Unify.Type (Type)
import Syntax.Position (Position)

regional :: Type s scope -> ST s Bool
unifyRegion :: Context s scope -> Position -> Type s scope -> Type s scope -> ST s ()
