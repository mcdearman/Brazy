-- |
-- Files as the runtime has them, for the modules that read and write, and
-- what goes wrong with them.
module System.IO.Internal
  ( module System.IO.Internal,
    IO (..),
  )
where

import Control.Exception (Thrown (..))
import Control.Monad.ST (RealWorld, ST)
import Data.Text (Text, pack, unpack)
import Hazy
  ( primCatch,
    primClose,
    primFileName,
    primFileState,
    primFlush,
    primIsEOF,
    primIsTerminal,
    primLastFailure,
    primOpen,
    primPeekChar,
    primReadAll,
    primReadChar,
    primReadLine,
    primRemoveFile,
    primSTBind,
    primSTPure,
    primThrow,
    primUnsafeCoerce,
    primWrite,
  )
import {-# BUILTIN #-} Hazy.Builtin
import System.IO.Error (ioError)

-- What an action does, as an action of the state of the world.
runIO :: IO a -> ST RealWorld a
runIO (IO action) = action

-- A handle is the number the system knows an open file by.
newtype Handle = Handle Int
  deriving (Eq)

instance Show Handle where
  showsPrec _ (Handle number) = showString "<handle " . shows number . showString ">"

-- |
-- What went wrong with input or output, as GHC has it: what kind of thing,
-- where, in the system's words, and of what handle or file.
data IOException = IOError
  { ioe_handle :: Maybe Handle,
    ioe_type :: IOErrorType,
    ioe_location :: String,
    ioe_description :: String,
    ioe_filename :: Maybe FilePath
  }

type IOError = IOException

instance Eq IOException where
  IOError handle kind location description file == IOError handle' kind' location' description' file' =
    handle == handle'
      && kind == kind'
      && location == location'
      && description == description'
      && file == file'

-- The file, or else the handle; where; what kind; and the system's words.
instance Show IOException where
  showsPrec _ (IOError handle kind location description file) =
    ( case file of
        Just name -> showString name . showString ": "
        Nothing -> case handle of
          Just handle -> showsPrec 11 handle . showString ": "
          Nothing -> id
    )
      . ( case location of
            "" -> id
            _ -> showString location . showString ": "
        )
      . showsPrec 11 kind
      . ( case description of
            "" -> id
            _ -> showString " (" . showString description . showString ")"
        )

data IOErrorType
  = AlreadyExists
  | NoSuchThing
  | ResourceBusy
  | ResourceExhausted
  | EOF
  | IllegalOperation
  | PermissionDenied
  | UserError
  | UnsatisfiedConstraints
  | SystemError
  | ProtocolError
  | OtherError
  | InvalidArgument
  | InappropriateType
  | HardwareFault
  | UnsupportedOperation
  | TimeExpired
  | ResourceVanished
  | Interrupted

instance Eq IOErrorType where
  x == y = errorTypeNumber x == errorTypeNumber y

errorTypeNumber :: IOErrorType -> Int
errorTypeNumber = \case
  AlreadyExists -> 0
  NoSuchThing -> 1
  ResourceBusy -> 2
  ResourceExhausted -> 3
  EOF -> 4
  IllegalOperation -> 5
  PermissionDenied -> 6
  UserError -> 7
  UnsatisfiedConstraints -> 8
  SystemError -> 9
  ProtocolError -> 10
  OtherError -> 11
  InvalidArgument -> 12
  InappropriateType -> 13
  HardwareFault -> 14
  UnsupportedOperation -> 15
  TimeExpired -> 16
  ResourceVanished -> 17
  Interrupted -> 18

instance Show IOErrorType where
  showsPrec _ kind = showString $ case kind of
    AlreadyExists -> "already exists"
    NoSuchThing -> "does not exist"
    ResourceBusy -> "resource busy"
    ResourceExhausted -> "resource exhausted"
    EOF -> "end of file"
    IllegalOperation -> "illegal operation"
    PermissionDenied -> "permission denied"
    UserError -> "user error"
    HardwareFault -> "hardware fault"
    InappropriateType -> "inappropriate type"
    Interrupted -> "interrupted"
    InvalidArgument -> "invalid argument"
    OtherError -> "failed"
    ProtocolError -> "protocol error"
    ResourceVanished -> "resource vanished"
    SystemError -> "system error"
    TimeExpired -> "timeout"
    UnsatisfiedConstraints -> "unsatisfied constraints"
    UnsupportedOperation -> "unsupported operation"

-- |
-- The kind of a failure the runtime reports, by its number: see
-- @failure@ in the runtime.
failureType :: Int -> IOErrorType
failureType = \case
  1 -> AlreadyExists
  2 -> NoSuchThing
  3 -> ResourceBusy
  4 -> ResourceExhausted
  7 -> PermissionDenied
  8 -> InappropriateType
  9 -> InvalidArgument
  _ -> OtherError


-- Throw an error of input or output from anywhere.
throwIOError :: IOError -> a
throwIOError problem =
  primThrow (Thrown "IOException" (-1) (pack (show problem)) (primUnsafeCoerce problem))

catch :: IO a -> (IOError -> IO a) -> IO a
catch (IO action) handler = IO (primCatch action handle)
  where
    handle thrown@(Thrown name _ _ value)
      | name == "IOException" = runIO (handler (primUnsafeCoerce value))
      | otherwise = primThrow thrown

-- |
-- What a handle is called where something goes wrong with it: the file it
-- is of, or what GHC calls the handles every program has.
handleName :: Handle -> IO String
handleName (Handle number) = case number of
  0 -> pure "<stdin>"
  1 -> pure "<stdout>"
  2 -> pure "<stderr>"
  _ -> IO (fmap unpack (primFileName number))

-- |
-- Fail as GHC does where a handle has nothing left to read.
endOfFile :: Handle -> String -> IO a
endOfFile handle location = do
  name <- handleName handle
  ioError (IOError (Just handle) EOF location "" (Just name))

-- |
-- Open a file to read, to write, to add to, or to read and write, as the
-- mode is 0, 1, 2 or 3, or make one that was not there to read and write,
-- as it is 4; or fail as GHC's @openFile@ does.
openDescriptor :: FilePath -> Int -> ST s Int
openDescriptor path mode =
  primSTBind (primOpen (pack path) mode) $ \number ->
    if number >= 0
      then primSTPure number
      else failed "openFile" path number

-- |
-- Fail with what the runtime said of something done to a file, whose kind
-- is the number it gave.
failed :: String -> FilePath -> Int -> ST s a
failed location path number =
  primSTBind primLastFailure $ \description ->
    throwIOError
      IOError
        { ioe_handle = Nothing,
          ioe_type = failureType (negate number - 1),
          ioe_location = location,
          ioe_description = unpack description,
          ioe_filename = Just path
        }

-- |
-- Take a file away, or fail as GHC's @removeFile@ does.
removeFile :: FilePath -> IO ()
removeFile path = IO $
  primSTBind (primRemoveFile (pack path)) $ \number ->
    if number >= 0 then primSTPure () else failed "removeLink" path number

-- A file opened to read, to write, to add to, or to read and write, as the
-- mode is 0, 1, 2 or 3. One that cannot be is an IOError, as in GHC.
open :: FilePath -> Int -> IO Handle
open path mode = IO (fmap Handle (openDescriptor path mode))

close :: Handle -> IO ()
close (Handle number) = IO (primClose number)

put :: Handle -> Text -> IO ()
put (Handle number) text = IO (primWrite number text)

flush :: Handle -> IO ()
flush (Handle number) = IO (primFlush number)

-- Everything left to read. Nothing is read lazily, so a file is closed once
-- it has been read.
contents :: Handle -> IO Text
contents (Handle number) = IO $ do
  text <- primReadAll number
  if number > 2 then primClose number else pure ()
  pure text

-- A line without its end, or nothing if there is no more to read.
line :: Handle -> IO (Maybe Text)
line (Handle number) = IO $ do
  text <- primReadLine number
  pure $ case unpack text of
    '1' : rest -> Just (pack rest)
    _ -> Nothing


-- The next character, left to be read, or an IOError at the end.
peekChar :: Handle -> IO Char
peekChar handle@(Handle number) = do
  code <- IO (primPeekChar number)
  if code < 0
    then endOfFile handle "hLookAhead"
    else pure (toEnum code)

atEnd :: Handle -> IO Bool
atEnd (Handle number) = IO (primIsEOF number)

terminal :: Handle -> IO Bool
terminal (Handle number) = IO (fmap (/= 0) (primIsTerminal number))

-- Whether a handle is open, and to what: 1 to read, 2 to write and 3 to do
-- both, or 0 if it is not.
state :: Handle -> IO Int
state (Handle number) = IO (primFileState number)

-- The next character a handle has, or the failure GHC's @hGetChar@ has at
-- the end.
handleChar :: Handle -> IO Char
handleChar handle@(Handle number) = do
  code <- IO (primReadChar number)
  if code < 0
    then endOfFile handle "hGetChar"
    else pure (toEnum code)

-- |
-- The next line a handle has, without its end, or the failure GHC's
-- @hGetLine@ has at the end.
handleLine :: Handle -> IO String
handleLine handle@(Handle number) = do
  text <- IO (primReadLine number)
  case unpack text of
    '1' : line -> pure line
    _ -> endOfFile handle "hGetLine"

-- The next line, or an IOError at the end.
nextLine :: Handle -> IO String
nextLine = handleLine

-- The next character, or an IOError at the end.
nextChar :: Handle -> IO Char
nextChar = handleChar
