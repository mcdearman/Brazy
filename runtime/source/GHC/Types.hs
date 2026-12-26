-- |
-- Multiplicities, which a function's arrow has where the @LinearTypes@
-- extension is on, as GHC's module of this name has them.
--
-- A multiplicity is of the kind 'Multiplicity', which has only 'One' and
-- 'Many' in it. A function @a %1 -> b@, of multiplicity 'One', is linear:
-- it uses its argument exactly once. A plain function, @a -> b@, is of
-- multiplicity 'Many'. A multiplicity may be a variable, as in
-- @a %m -> b@, or made of others: @MultMul m n@ is their product, which is
-- 'One' only if both are. Since there are only two multiplicities, a
-- multiplicity is a Boolean, with 'One' false and 'Many' true: the product
-- is or, 'MultMin' is and, 'MultXor' is exclusive or and 'MultNot' is not.
-- The checker makes multiplicities the same by Boolean unification, and
-- shows the ones it works out with these.
module GHC.Types
  ( Multiplicity,
    One,
    Many,
    MultMul,
    MultMin,
    MultXor,
    MultNot,
  )
where

import {-# BUILTIN #-} Hazy.Builtin
