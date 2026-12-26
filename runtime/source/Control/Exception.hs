module Control.Exception
  ( module Control.Exception,
    IOException,
  )
where

import Data.Kind (Representation, TYPE)
import Data.Text (Text, pack, unpack)
import Hazy (primCatch, primThrow, primUnsafeCoerce)
import System.IO.Internal (IO (..), runIO)
import System.IO.Internal (IOException)

-- |
-- Something of any type, as it was thrown.
data Any

-- |
-- What is thrown: the name of its type, what a program that does not catch
-- it exits with, how it is shown, and the value. The runtime looks at the
-- second and the third when nothing catches it. @Control.Exception@ throws
-- and catches these; an 'IOError' is one named @IOException@.
data Thrown = Thrown String Int Text Any

-- |
-- What 'error' throws: its message. Nothing that catches it says, and a
-- program that does not catch it ends with the message alone, and fails.
data ErrorCall = ErrorCall String

instance Show ErrorCall where
  showsPrec _ (ErrorCall message) = showString message

-- |
-- Throw what 'error' throws. What nothing catches is said as it is, and the
-- program fails: the status says so.
errorCall :: forall (r :: Representation) (a :: TYPE r). String -> a
errorCall message =
  primThrow (Thrown "ErrorCall" (-2) (pack message) (primUnsafeCoerce (ErrorCall message)))

-- |
-- What arithmetic throws, as GHC's does. Hazy throws only these two: for a
-- division by nothing, and for a ratio over nothing.
data ArithException
  = Overflow
  | Underflow
  | LossOfPrecision
  | DivideByZero
  | Denormal
  | RatioZeroDenominator
  deriving (Eq, Ord)

instance Show ArithException where
  showsPrec _ exception = showString $ case exception of
    Overflow -> "arithmetic overflow"
    Underflow -> "arithmetic underflow"
    LossOfPrecision -> "loss of precision"
    DivideByZero -> "divide by zero"
    Denormal -> "denormal"
    RatioZeroDenominator -> "Ratio has zero denominator"

-- |
-- Throw what arithmetic throws. What nothing catches is said as it is, and
-- the program fails, as with 'error'.
arithmetic :: ArithException -> a
arithmetic exception =
  primThrow (Thrown "ArithException" (-2) (pack (show exception)) (primUnsafeCoerce exception))

-- |
-- What is thrown where no pattern matches. GHC says where; Hazy does not
-- know by then.
data PatternMatchFail = PatternMatchFail String

instance Show PatternMatchFail where
  showsPrec _ (PatternMatchFail message) = showString message

-- |
-- Throw what is thrown where no pattern matches. The compiler puts this
-- where patterns run out, by way of "Hazy.Helper". It is a function, not
-- a value: a value that threw would be left being worked out, and would
-- seem to loop the next time it was asked for.
patternMatchFail :: b -> a
patternMatchFail _ =
  primThrow (Thrown "PatternMatchFail" (-2) (pack message) (primUnsafeCoerce (PatternMatchFail message)))
  where
    message = "Non-exhaustive patterns"

-- |
-- What a type of exception is called, to tell it from the others.
newtype Tag e = Tag String

-- |
-- A type whose values can be thrown. A handler catches the exceptions of
-- its own type and lets the rest go by.
--
-- Types are told apart by a name each gives itself. One that gives none is
-- taken for any other that gives none: a program is safe as long as it
-- throws one such type, or names them.
class (Show e) => Exception e where
  exceptionTag :: Tag e
  exceptionTag = Tag ""

  -- What a program that throws this and catches nothing exits with, or a
  -- negative number if that is a failure to be reported.
  exceptionStatus :: e -> Int
  exceptionStatus _ = -1

  -- The exception a handler is given, of what was thrown and how that is
  -- shown.
  caught :: Any -> Text -> e
  caught thrown _ = primUnsafeCoerce thrown

-- What is thrown is a 'Thrown', which the runtime has, so that what goes
-- wrong with input and output is thrown in the same way.

throw :: forall (r :: Representation) e (a :: TYPE r). (Exception e) => e -> a
throw exception =
  primThrow (Thrown name (exceptionStatus exception) (pack (show exception)) (primUnsafeCoerce exception))
  where
    Tag name = tagOf exception

tagOf :: (Exception e) => e -> Tag e
tagOf _ = exceptionTag

throwIO :: (Exception e) => e -> IO a
throwIO exception = pure () >>= \() -> throw exception

catch :: (Exception e) => IO a -> (e -> IO a) -> IO a
catch (IO action) handler = IO (primCatch action handle')
  where
    Tag wanted = handles handler
    handle' thrown@(Thrown name _ shown value)
      | wanted == name || wanted == "*" = runIO (handler (caught value shown))
      | otherwise = primThrow thrown

handles :: (Exception e) => (e -> IO a) -> Tag e
handles _ = exceptionTag

handle :: (Exception e) => (e -> IO a) -> IO a -> IO a
handle handler action = catch action handler

try :: (Exception e) => IO a -> IO (Either e a)
try action = catch (fmap Right action) (\exception -> pure (Left exception))

-- |
-- The first, and the second as well if the first throws, which is thrown
-- on as it was.
onException :: IO a -> IO b -> IO a
onException (IO action) (IO cleanup) = IO (primCatch action (\thrown -> cleanup >> primThrow (thrown :: Thrown)))

-- | The first, and then the second, whether the first gives or throws.
finally :: IO a -> IO b -> IO a
finally action cleanup = do
  result <- action `onException` cleanup
  _ <- cleanup
  pure result

-- |
-- What is had for a while: it is had, used, and given back, whether its
-- use gives or throws.
bracket :: IO a -> (a -> IO b) -> (a -> IO c) -> IO c
bracket acquire release use = do
  resource <- acquire
  result <- use resource `onException` release resource
  _ <- release resource
  pure result

bracket_ :: IO a -> IO b -> IO c -> IO c
bracket_ before after thing = bracket before (const after) (const thing)

-- | What is had, given back only if its use throws.
bracketOnError :: IO a -> (a -> IO b) -> (a -> IO c) -> IO c
bracketOnError acquire release use = do
  resource <- acquire
  use resource `onException` release resource

-- | Nothing is thrown at a program from outside, so there is nothing to
-- hold off.
mask_ :: IO a -> IO a
mask_ action = action

uninterruptibleMask_ :: IO a -> IO a
uninterruptibleMask_ action = action

evaluate :: a -> IO a
evaluate value = pure () >>= \() -> value `seq` pure value

-- |
-- Any exception at all, as how it is shown.
data SomeException = SomeException String

instance Show SomeException where
  showsPrec _ (SomeException shown) = showString shown

-- What 'error' throws. One that nothing catches ends the program with its
-- message, as an error does.
instance Exception ErrorCall where
  exceptionTag = Tag "ErrorCall"
  exceptionStatus _ = -2

-- What a division by nothing throws, which ends a program that does not
-- catch it as an error does.
instance Exception ArithException where
  exceptionTag = Tag "ArithException"
  exceptionStatus _ = -2

-- What is thrown where no pattern matches.
instance Exception PatternMatchFail where
  exceptionTag = Tag "PatternMatchFail"
  exceptionStatus _ = -2

instance Exception SomeException where
  exceptionTag = Tag "*"
  caught _ shown = SomeException (unpack shown)

data AsyncException
  = StackOverflow
  | HeapOverflow
  | ThreadKilled
  | UserInterrupt
  deriving (Show)

instance Exception AsyncException where
  exceptionTag = Tag "AsyncException"

-- What goes wrong with input and output, which the Prelude throws.
instance Exception IOException where
  exceptionTag = Tag "IOException"
