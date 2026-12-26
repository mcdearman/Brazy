module Prelude
  ( Bool
      ( False,
        True
      ),
    (&&),
    (||),
    not,
    otherwise,
    Maybe
      ( Nothing,
        Just
      ),
    maybe,
    Either
      ( Left,
        Right
      ),
    either,
    Ordering
      ( LT,
        EQ,
        GT
      ),
    Char,
    String,
    fst,
    snd,
    curry,
    uncurry,
    Eq
      ( (==),
        (/=)
      ),
    Ord
      ( compare,
        (<),
        (<=),
        (>),
        (>=),
        max,
        min
      ),
    Enum
      ( succ,
        pred,
        toEnum,
        fromEnum,
        enumFrom,
        enumFromThen,
        enumFromTo,
        enumFromThenTo
      ),
    Bounded
      ( minBound,
        maxBound
      ),
    Int,
    Integer,
    Float,
    Double,
    Rational,
    Word,
    Num
      ( (+),
        (-),
        (*),
        negate,
        abs,
        signum,
        fromInteger
      ),
    Real
      ( toRational
      ),
    Integral
      ( quot,
        rem,
        div,
        mod,
        quotRem,
        divMod,
        toInteger
      ),
    Fractional
      ( (/),
        recip,
        fromRational
      ),
    Floating
      ( pi,
        exp,
        log,
        sqrt,
        (**),
        logBase,
        sin,
        cos,
        tan,
        asin,
        acos,
        atan,
        sinh,
        cosh,
        tanh,
        asinh,
        acosh,
        atanh
      ),
    RealFrac
      ( properFraction,
        truncate,
        round,
        ceiling,
        floor
      ),
    RealFloat
      ( floatRadix,
        floatDigits,
        floatRange,
        decodeFloat,
        encodeFloat,
        exponent,
        significand,
        scaleFloat,
        isNaN,
        isInfinite,
        isDenormalized,
        isNegativeZero,
        isIEEE,
        atan2
      ),
    subtract,
    even,
    odd,
    gcd,
    lcm,
    (^),
    (^^),
    fromIntegral,
    realToFrac,
    Semigroup
      ( (<>)
      ),
    Monoid
      ( mempty,
        mappend,
        mconcat
      ),
    Functor
      ( fmap,
        (<$)
      ),
    (<$>),
    Applicative
      ( pure,
        (<*>),
        liftA2,
        (*>),
        (<*)
      ),
    Monad
      ( (>>=),
        (>>),
        return
      ),
    MonadFail
      ( fail
      ),
    mapM_,
    sequence_,
    (=<<),
    Foldable
      ( foldMap,
        foldr,
        foldl,
        foldl',
        foldr1,
        foldl1,
        null,
        length,
        elem,
        maximum,
        minimum,
        sum,
        product
      ),
    Traversable
      ( traverse,
        sequenceA,
        mapM,
        sequence
      ),
    id,
    const,
    (.),
    flip,
    ($),
    until,
    asTypeOf,
    error,
    errorWithoutStackTrace,
    undefined,
    seq,
    ($!),
    map,
    (++),
    filter,
    head,
    last,
    tail,
    init,
    (!!),
    null,
    length,
    reverse,
    and,
    or,
    any,
    all,
    concat,
    concatMap,
    scanl,
    scanl1,
    scanr,
    scanr1,
    iterate,
    repeat,
    replicate,
    cycle,
    take,
    drop,
    takeWhile,
    dropWhile,
    span,
    break,
    splitAt,
    notElem,
    lookup,
    zip,
    zip3,
    zipWith,
    zipWith3,
    unzip,
    unzip3,
    lines,
    words,
    unlines,
    unwords,
    ShowS,
    Show
      ( showsPrec,
        show,
        showList
      ),
    shows,
    showChar,
    showString,
    showParen,
    ReadS,
    Read
      ( readsPrec,
        readList
      ),
    reads,
    readParen,
    read,
    lex,
    IO,
    putChar,
    putStr,
    putStrLn,
    print,
    getChar,
    getLine,
    getContents,
    interact,
    FilePath,
    readFile,
    writeFile,
    appendFile,
    readIO,
    readLn,
    IOError,
    ioError,
    userError,
  )
where

import Control.Monad ((=<<))
import Data.Bool (not, otherwise, (&&), (||))
import Data.Either (Either (Left, Right), either)
-- Foldable, Traversable and IO are builtin in Brazy: they come from
-- Hazy.Builtin, and only the functions of them from their modules.
import Data.Foldable
  ( all,
    and,
    any,
    concat,
    concatMap,
    mapM_,
    notElem,
    or,
    sequence_,
  )
import Data.Function (const, flip, id, ($), (.))
import Data.Functor ((<$>))
import Data.Kind (Representation, TYPE)
import Data.List
  ( break,
    cycle,
    drop,
    dropWhile,
    filter,
    head,
    init,
    iterate,
    last,
    lookup,
    map,
    repeat,
    replicate,
    reverse,
    scanl,
    scanl1,
    scanr,
    scanr1,
    span,
    splitAt,
    tail,
    take,
    takeWhile,
    unzip,
    unzip3,
    zip,
    zip3,
    zipWith,
    zipWith3,
    (!!),
    (++),
  )
import Data.Maybe (Maybe (Just, Nothing), maybe)
import Data.Ratio (Rational)
import Data.String (String, lines, unlines, unwords, words)
import Data.Tuple (curry, fst, snd, uncurry)
import Control.Exception (errorCall)
import {-# BUILTIN #-} Hazy.Builtin
import Hazy.Helper (Strict (Strict))
import Numeric (readFloat, readSigned, showFloat)
import System.IO
  ( FilePath,
    appendFile,
    getChar,
    getContents,
    getLine,
    interact,
    print,
    putChar,
    putStr,
    putStrLn,
    readFile,
    readIO,
    readLn,
    writeFile,
  )
import System.IO.Error (ioError, userError)
import System.IO.Internal (IOError)
import Text.Read (ReadS, lex, read, readParen, reads)
import Text.Show (ShowS, showChar, showParen, showString, shows)
import Prelude ()

infixr 8 ^, ^^

infixr 0 $!, `seq`

subtract :: (Num a) => a -> a -> a
subtract = flip (-)

even, odd :: (Integral a) => a -> Bool
even n = n `rem` 2 == 0
odd = not . even

gcd :: (Integral a) => a -> a -> a
gcd 0 0 = error "Prelude.gcd: gcd 0 0 is undefined"
gcd x y = gcd' (abs x) (abs y)
  where
    gcd' x 0 = x
    gcd' x y = gcd' y (x `rem` y)

lcm :: (Integral a) => a -> a -> a
lcm _ 0 = 0
lcm 0 _ = 0
lcm x y = abs ((x `quot` (gcd x y)) * y)

(^) :: (Num a, Integral b) => a -> b -> a
x ^ 0 = 1
x ^ n | n > 0 = f x (n - 1) x
  where
    f _ 0 y = y
    f x n y = g x n
      where
        g x n
          | even n = g (x * x) (n `quot` 2)
          | otherwise = f x (n - 1) (x * y)
_ ^ _ = error "Prelude.^: negative exponent"

(^^) :: (Fractional a, Integral b) => a -> b -> a
x ^^ n = if n >= 0 then x ^ n else recip (x ^ (-n))

fromIntegral :: (Integral a, Num b) => a -> b
fromIntegral = fromInteger . toInteger

realToFrac :: (Real a, Fractional b) => a -> b
realToFrac = fromRational . toRational

seq :: a -> b -> b
seq a b = case Strict a of Strict _ -> b

($!) :: forall (r :: Representation) a (b :: TYPE r). (a -> b) -> a -> b
f $! x = case Strict x of Strict x -> f x

until :: (a -> Bool) -> (a -> a) -> a -> a
until p f x
  | p x = x
  | otherwise = until p f (f x)

asTypeOf :: a -> a -> a
asTypeOf = const

-- |
-- It gives nothing back, so it can be used where a value kept in any way is
-- wanted.
error :: forall (r :: Representation) (a :: TYPE r). String -> a
error = errorCall

-- There is no stack trace to leave out.
errorWithoutStackTrace :: forall (r :: Representation) (a :: TYPE r). [Char] -> a
errorWithoutStackTrace = error

undefined :: a
undefined = error "Prelude.undefined"
