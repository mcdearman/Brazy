{-# LANGUAGE MagicHash #-}
-- |
-- The unboxed types, @Int#@ and @Double#@, and what is done with them.
--
-- An @Int#@ is the value of an @Int@ and a @Double#@ the value of a
-- @Double@, held as they are: an @Int#@ in a machine word, beside its tag,
-- and a @Double#@ as the 64 bits of a double. A value of one is always
-- evaluated, so a name for one is always bound strictly, as @!Int# ->
-- Int#@ binds its parameter, and a field of one is strict. @Int@ and
-- @Double@ stay boxed: 'boxInt' makes an @Int@ of an @Int#@, which is
-- nothing at run time, and 'unboxInt' evaluates an @Int@ to its @Int#@.
--
-- A number written with a @#@ after it, @3#@, is an @Int#@, and one with a
-- point and @##@ after it, @2.5##@, is a @Double#@. A comparison gives a
-- 'Bool'.
module GHC.Exts
  ( Int#,
    Double#,
    boxInt,
    unboxInt,
    boxDouble,
    unboxDouble,
    (+#),
    (-#),
    (*#),
    quotInt#,
    remInt#,
    negateInt#,
    (==#),
    (/=#),
    (<#),
    (<=#),
    (>#),
    (>=#),
    (+##),
    (-##),
    (*##),
    (/##),
    (**##),
    negateDouble#,
    fabsDouble#,
    expDouble#,
    logDouble#,
    sqrtDouble#,
    sinDouble#,
    cosDouble#,
    tanDouble#,
    asinDouble#,
    acosDouble#,
    atanDouble#,
    sinhDouble#,
    coshDouble#,
    tanhDouble#,
    asinhDouble#,
    acoshDouble#,
    atanhDouble#,
    (==##),
    (/=##),
    (<##),
    (<=##),
    (>##),
    (>=##),
    int2Double#,
    double2Int#,
  )
where

import {-# BUILTIN #-} Hazy.Builtin
import Data.Bool (not, (||))
import Hazy

infix 4 /=#, <#, >#, >=#, ==##, /=##, <##, <=##, >##, >=##

(/=#), (<#), (>#), (>=#) :: !Int# -> !Int# -> Bool
x /=# y = not (x ==# y)
x <# y = not (y <=# x)
x ># y = not (x <=# y)
x >=# y = y <=# x

(==##), (/=##), (<##), (<=##), (>##), (>=##) :: !Double# -> !Double# -> Bool
x ==## y = primEqualInt (compareDouble# x y) 1
x /=## y = not (x ==## y)
x <## y = primEqualInt (compareDouble# x y) 0
x <=## y = primLessThenEqualInt (compareDouble# x y) 1
x >## y = primEqualInt (compareDouble# x y) 2
x >=## y = let order = compareDouble# x y in primEqualInt order 1 || primEqualInt order 2

-- |
-- The @Double#@ nearest an @Int#@.
int2Double# :: !Int# -> Double#
int2Double# x = unboxDouble (primFloatFromInteger 64 (primIntToInteger (boxInt x)))

-- |
-- An @Double#@ without what is after its point, as an @Int#@.
double2Int# :: !Double# -> Int#
double2Int# x = unboxInt (primIntegerTruncateToInt (primFloatTruncate (boxDouble x)))
