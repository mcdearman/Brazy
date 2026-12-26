{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The command line. It reads the flags, loads the packages (@hazy-internal@
-- and @base@, unless @--bare@ or @--bare-runtime@ leaves them out) and the
-- modules it is given, files or directories of them, and takes them as far
-- through the pipeline as it is asked: checking by default, or printing a
-- stage, running the program on the AxCut machine, compiling it with clang
-- to a native executable or object, writing a package (@--pack@), or
-- starting an interactive session.
module Main (main) where

import qualified AxCut.Cycles as Cycles (describe, faulty, findings)
import qualified AxCut.Lower as AxCut (lower)
import qualified AxCut.Machine as AxCut (run)
import qualified AxCut.Printer as AxCut (print)
import Control.Exception (catch)
import Control.Monad (zipWithM_)
import qualified Core.Eta as Eta (expand)
import qualified Core.Inline as Inline (expand)
import qualified Core.Tree.Module as Core (Module, name)
import qualified Core.Tree.Module as Module (simplify)
import Data.Char (toLower, toUpper)
import Data.Foldable (for_, toList, traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Traversable (for)
import Data.Functor.Identity (Identity (..))
import Data.List (sort)
import Data.List.Reverse (List (..))
import qualified Data.Map as Map
import Data.Text (Text, intercalate, pack, unpack)
import qualified Data.Text.IO as Text.IO
import qualified Data.Text.Lazy as Lazy.Text
import qualified Data.Text.Lazy.Builder as Builder
import qualified Data.Text.Lazy.IO as Text.Lazy.IO
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import Error (HazyError)
import qualified Error (allow, fail, types)
import qualified Generate.Mangle as Mangle (pathListed, pathSys)
import qualified AxCut.Lower as AxCut (lowerUnit)
import qualified LLVM.FromAxCut as LLVM
  ( Unit (..),
    arm64,
    calling,
    checking,
    generate,
    generateUnit,
    lending,
    windows,
    withoutReuse,
  )
import Package as X (Module (Module), Package (Package))
import qualified Package
import Repl (Compiler (..), repl)
import qualified Repl (source)
import qualified Semantic.Check.Go.Module as Module (check)
import Semantic.Check.Warning (Warning)
import qualified Semantic.Check.Warning as Warning
import qualified Semantic.Layout as Layout
import qualified Semantic.Resolve.Go.Module as Module (resolve)
import qualified Semantic.Scope as Scope
import qualified Semantic.Stage as Stage
import qualified Semantic.Tree.Module as Module (connect, seperate)
import qualified Semantic.Tree.Module as Semantic (Module, name)
import Syntax.Literate (unlit)
import qualified Sequent.FromCore as Sequent (Unit (..), Unshared (..), complete, reached, start, unit, units)
import qualified Sequent.Printer as Sequent (print)
import qualified Sequent.Tree as Sequent (Program (..))
import qualified AxCut.Tree as AxCut (Program (..))
import qualified Sequent.Runtime as Runtime (main, showGlobal)
import Syntax.Extensions (Extensions, hazy)
import Syntax.Lexer
  ( FullQualifiers (..),
    Qualifiers (..),
    constructorIdentifier,
    extend,
  )
import qualified Syntax.Lexer as Lexer
import qualified Syntax.Parser as Parser (parse)
import Syntax.ParserCombinator (internal, parse, startStream)
import Syntax.Position (Position)
import qualified Syntax.Tree.Module as Module (parse)
import qualified Syntax.Tree.Module as Syntax (Module, assumeName, name)
import qualified Syntax.Variable as Variable
import System.Console.GetOpt (ArgDescr (..), ArgOrder (..), OptDescr (..), getOpt, usageInfo)
import System.Directory (createDirectoryIfMissing, doesFileExist, getFileSize, listDirectory, removeFile)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (exitFailure)
import System.FilePath
  ( dropExtension,
    dropFileName,
    dropTrailingPathSeparator,
    hasDrive,
    pathSeparators,
    takeDirectory,
    takeExtension,
    takeFileName,
    (</>),
  )
import System.IO
  ( IOMode (..),
    hClose,
    hFlush,
    hPutStrLn,
    hSetEncoding,
    hSetNewlineMode,
    noNewlineTranslation,
    openFile,
    stderr,
    stdout,
    utf8,
  )
import System.Info (os)
import System.Process (callProcess)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Array (withArray0)
import Foreign.Marshal.Utils (withMany)
import Foreign.Ptr (Ptr, nullPtr)
import System.IO.Unsafe (unsafeInterleaveIO, unsafePerformIO)
import Status (Status)
import qualified Status (finished, progress, start, status, warning)
import Verbose (runVerbose)
import qualified Workers (sideBySide)
import Prelude hiding (Show (show))
import qualified Prelude

data Loaded
  = Root
      { extensions :: !Extensions,
        name :: !Text,
        contents :: Text
      }
  | Inner
      { extensions :: !Extensions,
        path :: !FullQualifiers,
        name :: !Text,
        contents :: Text
      }

loadModule :: FilePath -> IO Text
loadModule file = unsafeInterleaveIO $ do
  handle <- openFile file ReadMode
  hSetEncoding handle utf8
  Text.IO.hGetContents handle

loadModules :: Extensions -> FilePath -> IO [Loaded]
loadModules extensions = loadModules []
  where
    loadModules :: [FilePath] -> FilePath -> IO [Loaded]
    loadModules modulePath file = case takeExtension file of
      "" -> do
        -- A file with no extension, such as what a test is to print, is
        -- not a module and has none inside it.
        plain <- doesFileExist file
        if plain
          then pure []
          else do
            -- In order, so that what is made of a program does not depend on
            -- the order a system happens to keep its files in.
            children <- sort <$> listDirectory file
            let normalize (h : t) = dropExtension (toUpper h : t)
                normalize [] = error "empty path"
                recurse name = loadModules (normalize name : modulePath) (file </> name)
            inner <- traverse recurse children
            pure (concat inner)
      ".hs" -> source id modulePath file
      -- Literate source, of which only the program is read.
      ".lhs" -> source unlit modulePath file
      ".hs-boot" -> pure []
      extension -> do
        putStrLn $ "Unknown file extension (" ++ extension ++ "): " ++ file
        exitFailure
    source :: (Text -> Text) -> [FilePath] -> FilePath -> IO [Loaded]
    source program modulePath file =
      let qualifiers = foldl (:.) Local (constructorIdentifier . pack <$> reverse modulePath)
       in case qualifiers of
            (modulePath :. moduleName)
              | path <- modulePath :.. moduleName -> do
                  contents <- program <$> loadModule file
                  pure [Inner {extensions, path, name = pack file, contents}]
            _ -> do
              contents <- program <$> loadModule file
              pure [Root {extensions, name = pack file, contents}]

loadPackage :: Package -> [Loaded]
loadPackage Package {extensions, modules} = map loadModule modules
  where
    loadModule Module {path, name, header} =
      Inner
        { extensions = foldl extend hazy extensions,
          path,
          name,
          contents = header
        }

stage1 :: Debug -> Vector Loaded -> IO (Vector (Syntax.Module Position))
stage1 verbose = case verbose of
  Debug -> runVerbose . traverse parse
  Normal -> pure . runIdentity . traverse parse
  where
    parse Root {extensions, name, contents} = Parser.parse extensions Module.parse name contents
    parse Inner {extensions, path, name, contents} =
      Syntax.assumeName path
        <$> Parser.parse extensions Module.parse name contents

stage2 ::
  Debug ->
  Vector (Syntax.Module Position) ->
  IO (Vector (Semantic.Module Identity Layout.Normal Stage.Resolve Scope.Global))
stage2 verbose = case verbose of
  Debug -> runVerbose . Module.resolve
  Normal -> pure . runIdentity . Module.resolve

stage2x ::
  Debug ->
  Vector (Semantic.Module Identity Layout.Normal Stage.Resolve Scope.Global) ->
  IO (Vector (Semantic.Module Identity Layout.Group Stage.Resolve Scope.Global))
stage2x _ = pure . Module.connect

-- |
-- Check the modules. What checking them warns of comes with them, and is
-- known once they are checked through.
stage3 ::
  Debug ->
  Vector (Semantic.Module Identity Layout.Normal Stage.Resolve Scope.Global) ->
  IO (Vector (Semantic.Module Identity Layout.Normal Stage.Check Scope.Global), [Warning])
stage3 _ modules = do
  let (checked, warnings) = Module.check (Module.connect modules)
  pure (Module.seperate checked, warnings)

stage4 ::
  Debug ->
  Vector (Semantic.Module Identity Layout.Normal Stage.Check Scope.Global) ->
  IO (Vector Core.Module)
stage4 _ = pure . Inline.expand . Eta.expand . Vector.map Module.simplify

-- |
-- What a directory is called: its own name, without what it is in.
packageName :: FilePath -> String
packageName = takeFileName . dropTrailingPathSeparator

-- |
-- The name of a module, as it is said to someone.
moduleName :: FullQualifiers -> String
moduleName = Lazy.Text.unpack . Builder.toLazyText . Variable.print'

-- |
-- Take some modules through a stage, one at a time, saying how far along it
-- is. A module's errors are found when it is its turn.
forceModules :: (Foldable t, Prelude.Show a) => String -> Show -> Status -> (a -> FullQualifiers) -> t a -> IO ()
forceModules stage show progress name modules = do
  traverse_ go $ zip [1 ..] (toList modules)
  case show of
    NoShow -> Status.finished progress $ map toLower stage ++ " " ++ counted total
    Show -> pure ()
  where
    total = length modules
    counted 1 = "1 module"
    counted count = Prelude.show count ++ " modules"
    go (index, modulex) = do
      Status.progress progress stage index total (moduleName (name modulex))
      case show of
        NoShow -> do
          -- todo, implement deepseq
          -- this is a horrible hack
          () <- pure $ seq (length (Prelude.show modulex)) ()
          pure ()
        Show -> do
          print modulex

data Mode
  = Help
  | Parse
  | Resolve
  | Group
  | Check
  | Simplify
  | Sequent
  | AxCut
  | Run
  | Cycles
  | LLVM
  | Native FilePath
  | Object FilePath
  | Repl
  | Generate FilePath

data Verbose
  = Quiet
  | Loud

data Debug
  = Normal
  | Debug

data Show
  = Show
  | NoShow

data Failure
  = Attempt
  | Expect String

data Format
  = Full
  | Pack

data Bare
  = Standard
  | Runtime
  | Bare

-- |
-- How a native program meets its packages.
data Linking
  = -- | Each package was compiled by itself and is linked in.
    Separate
  | -- | The packages are compiled again, as part of the program.
    Whole

data Execute = Execute
  { linking :: !Linking,
    reusing :: !Bool,
    lending :: !Bool,
    checking :: !Bool,
    include :: List String,
    modules :: List String,
    packages :: List String,
    language :: List String,
    mode :: !Mode,
    verbose :: !Verbose,
    debug :: !Debug,
    failure :: !Failure,
    show :: !Show,
    format :: !Format,
    bare :: !Bare,
    optimization :: !Int
  }

defaultx :: Execute
defaultx =
  Execute
    { linking = Separate,
      reusing = True,
      lending = True,
      checking = False,
      include = Nil,
      modules = Nil,
      packages = Nil,
      language = Nil,
      mode = Check,
      verbose = Loud,
      debug = Normal,
      failure = Attempt,
      show = NoShow,
      format = Full,
      bare = Standard,
      optimization = 1
    }

order :: ArgOrder (Execute -> Execute)
order = ReturnInOrder wrap
  where
    wrap path execute@Execute {modules} = execute {modules = modules :> path}

options :: [OptDescr (Execute -> Execute)]
options =
  [ Option [] ["help"] (NoArg help) "Print Help",
    Option [] ["parse"] (NoArg parse) "Parse source",
    Option [] ["resolve"] (NoArg resolve) "Resolve source",
    Option [] ["check"] (NoArg check) "Typecheck source",
    Option ['o'] [] (ReqArg generate "PATH") "Compile the program to a native executable, or with --pack write the package",
    Option ['I'] [] (ReqArg include "PATH") "Add directory to search path",
    Option [] ["package"] (ReqArg package "NAME or PATH ('./...' or '/...')") "Load a package.",
    Option [] ["pack"] (NoArg pack) "Emit package",
    Option ['X'] [] (ReqArg extension "EXTENSION") "Enable extension",
    Option ['q'] [""] (NoArg quiet) "Don't show messages when compiling",
    Option [] ["bare"] (NoArg bare) "Don't include runtime and base package",
    Option [] ["bare-runtime"] (NoArg bareRuntime) "Don't include base package",
    Option [] ["debug-group"] (NoArg group) "Group source",
    Option [] ["debug-simplify"] (NoArg simplify) "Simplify source",
    Option [] ["debug-sequent"] (NoArg sequent) "Show the program in the sequent calculus",
    Option [] ["debug-axcut"] (NoArg axcut) "Show the program in AxCut",
    Option [] ["run-axcut"] (NoArg runAxCut) "Run the program on the AxCut machine",
    Option [] ["check-cycles"] (NoArg checkCycles) "Check that nothing the modules make can hold itself, and say where it could",
    Option [] ["debug-llvm"] (NoArg llvm) "Show the program in LLVM IR",
    Option [] ["native"] (ReqArg native "PATH") "Compile the program to a native executable",
    Option [] ["native-object"] (ReqArg object "PATH") "Compile the modules to native objects in a directory, for a package",
    Option [] ["whole"] (NoArg whole') "Compile packages again with the program, instead of linking them",
    Option [] ["no-reuse"] (NoArg noReuse) "Never build a value in the place of one just taken apart",
    Option [] ["no-lend"] (NoArg noLend) "Never lend a function what it only reads",
    Option ['O'] [] (OptArg optimize "LEVEL") "Optimize: 0 to compile quickly, 1 (the default, and -O alone) for both, 2 for the fastest program",
    Option [] ["checked"] (NoArg checkedx) "Make a program whose counts of references can be checked as it runs",
    Option [] ["repl"] (NoArg interactive) "Start an interactive session",
    Option [] ["debug-message"] (NoArg debug) "Show debug messages",
    Option [] ["debug-show"] (NoArg show) "Show internal AST",
    Option [] ["debug-fail"] (ReqArg fail "ERROR") "Expect failure"
  ]
  where
    help execute = execute {mode = Help}
    parse execute = execute {mode = Parse}
    resolve execute = execute {mode = Resolve}
    group execute = execute {mode = Group}
    check execute = execute {mode = Check}
    simplify execute = execute {mode = Simplify}
    sequent execute = execute {mode = Sequent}
    axcut execute = execute {mode = AxCut}
    runAxCut execute = execute {mode = Run}
    checkCycles execute = execute {mode = Cycles}
    interactive execute = execute {mode = Repl}
    llvm execute = execute {mode = LLVM}
    native path execute = execute {mode = Native path}
    object path execute = execute {mode = Object path}
    whole' execute = execute {linking = Whole}
    noReuse execute = execute {reusing = False}
    noLend execute = execute {lending = False}
    checkedx execute = execute {checking = True}
    optimize level execute = execute {optimization = leveled level}
      where
        leveled Nothing = 1
        leveled (Just text)
          | text == "0" = 0
          | text == "1" = 1
          | text == "2" = 2
          | otherwise = error ("no optimization level " ++ text ++ ", only 0, 1 and 2")
    generate path execute = execute {mode = Generate path}
    debug execute = execute {debug = Debug}
    fail error execute = execute {failure = Expect error}
    include path execute@Execute {include} = execute {include = include :> path}
    package path execute@Execute {packages} = execute {packages = packages :> path}
    show execute = execute {show = Show}
    quiet execute = execute {verbose = Quiet}
    pack execute = execute {format = Pack}
    bare execute = execute {bare = Bare}
    bareRuntime execute = execute {bare = Runtime}
    extension extension execute@Execute {language} = execute {language = language :> extension}

main :: IO ()
main = getArgs >>= main''

main' :: String -> IO ()
main' args = main'' (words args)

main'' :: [String] -> IO ()
main'' args = case getOpt order options args of
  (_, _, errors@(_ : _)) -> do
    traverse_ putStrLn errors
    exitFailure
  (_, _ : _, _) -> error "flags not processed"
  (flags, [], []) -> do
    -- What is printed ends its lines the same way on every system, so that
    -- it can be compared with what is expected.
    hSetNewlineMode stdout noNewlineTranslation
    hSetNewlineMode stderr noNewlineTranslation
    let Execute
          { linking,
            reusing,
            lending,
            checking,
            include,
            modules,
            packages,
            mode,
            verbose,
            debug,
            failure,
            show,
            format,
            bare,
            language,
            optimization
          } =
            foldl (flip id) defaultx flags
    progress <- Status.start $ case verbose of
      Loud -> True
      Quiet -> False
    language <- pure $ pack <$> toList language
    let extensions = foldl extend hazy toggles
          where
            toggles = parse Lexer.toggle . startStream internal <$> language
    let builtin = case bare of
          Bare -> []
          Runtime -> ["hazy-internal"]
          Standard -> ["hazy-internal", "base"]

    exe <- getExecutablePath
    let root = takeDirectory (takeDirectory exe)
        package = root </> "lib" </> "hazy" </> "packages"
        pathize name = case name of
          '.' : c : _ | c `elem` pathSeparators -> name
          _ | hasDrive name -> name
          _ -> package </> name
    packages <- traverse (Package.load . pathize) (builtin ++ toList packages)
    let given = modules
    let system = Vector.fromList $ concatMap loadPackage packages
    include <- Vector.fromList . concat <$> traverse (loadModules extensions) (toList include)
    modules <- Vector.fromList . concat <$> traverse (loadModules extensions) (toList modules)
    -- What checking warns of, once the modules are checked.
    warned <- newIORef []
    let headers = system <> include
        split = length headers
        all = headers <> modules
        help = putStr $ usageInfo "hazy [options] folders..." options
        -- What is made of a program is an executable, however it is asked
        -- for.
        asked = case (mode, format) of
          (Generate target, Full) -> Native target
          _ -> mode
        run = case asked of
          Repl -> do
            parsed <- newIORef Map.empty
            verified <- newIORef Nothing
            repl (session parsed verified) (toList given)
          _ | null modules -> help
          Help -> help
          Parse -> do
            all <- stage1 debug all
            forceModules "Parsing" show progress Syntax.name (Vector.drop split all)
          Resolve -> do
            all <- stage1 debug all
            all <- stage2 debug all
            forceModules "Resolving" show progress Semantic.name (Vector.drop split all)
          Group -> do
            all <- stage1 debug all
            all <- stage2 debug all
            all <- stage2x debug all
            forceModules "Grouping" show progress Semantic.name (Vector.drop split all)
          Check -> do
            all <- stage1 debug all
            all <- stage2 debug all
            all <- checkWarned all
            forceModules "Checking" show progress Semantic.name (Vector.drop split all)
            warnChecked
          Simplify -> do
            all <- stage1 debug all
            all <- stage2 debug all
            all <- checkWarned all
            all <- stage4 debug all
            forceModules "Simplifying" show progress Core.name (Vector.drop split all)
          Sequent -> do
            (program, _) <- whole all
            hSetEncoding stdout utf8
            Text.Lazy.IO.putStr $ Builder.toLazyText $ Sequent.print program
          AxCut -> do
            (program, _) <- whole all
            hSetEncoding stdout utf8
            Text.Lazy.IO.putStr $ Builder.toLazyText $ AxCut.print $ AxCut.lower program
          Run -> do
            (program, _) <- whole all
            hSetEncoding stdout utf8
            AxCut.run $ AxCut.lower program
            -- Everything the program reaches has been checked by the time
            -- it ends.
            warnChecked
          -- Every definition of the modules that are not a package's is
          -- checked, as they would be compiled to an object: a package is
          -- checked by itself.
          Cycles -> do
            Sequent.Unit {own, shared, arities} <- unit all
            let found = Cycles.findings (Map.union (AxCut.lowerUnit arities own) (AxCut.lowerUnit arities shared))
            hSetEncoding stdout utf8
            for_ (filter (not . Cycles.faulty) found) $ \finding ->
              putStrLn $ "note: " ++ Cycles.describe finding
            refuseCycles found
            Status.finished progress "no cycles"
          LLVM -> do
            (program, lends) <- whole all
            hSetEncoding stdout utf8
            Text.Lazy.IO.putStr $ Builder.toLazyText $ LLVM.generate (machine lends) $ AxCut.lower program
          Native target -> do
            createDirectoryIfMissing True (dropFileName target)
            let runtime = root </> "lib" </> "hazy" </> "native" </> library
            Status.status progress "Compiling" (packageName target ++ " to native code")
            case linking of
              Whole -> do
                (program, lends) <- whole all
                let lowered = AxCut.lower program
                checkCycles (AxCut.definitions lowered)
                emit (target ++ ".ll") $ LLVM.generate (machine lends) lowered
                warnChecked
                finishWith (Status.finished progress (packageName target)) "clang" $
                  [clangLevel, "-Wno-override-module"]
                    ++ sections
                    ++ [target ++ ".ll", runtime]
                    ++ strip
                    ++ ["-o", executable target]
              Separate -> do
                Sequent.Unit {own, shared, lends, arities, unshared} <-
                  Sequent.reached (Sequent.start Runtime.main) <$> unit all
                warn unshared
                warnChecked
                let defined = AxCut.lowerUnit arities own
                    shared' = AxCut.lowerUnit arities shared
                checkCycles (Map.union defined shared')
                emit (target ++ ".ll") $
                  LLVM.generateUnit
                    (machine lends)
                    LLVM.Unit
                      { defined,
                        shared = shared',
                        start = Just (AxCut.entry (AxCut.lower (startProgram)))
                      }
                objects <- concat <$> traverse packageObjects packages
                Status.status progress "Linking" target
                finishWith (Status.finished progress (packageName target)) "clang" $
                  [clangLevel, "-Wno-override-module"]
                    ++ sections
                    ++ [target ++ ".ll"]
                    ++ objects
                    ++ [runtime]
                    ++ strip
                    ++ ["-o", executable target]
          -- Each module is compiled by itself, to an object of its own. The
          -- modules are checked together, and by the time LLVM is written
          -- what one uses of another is only a name, so it makes no
          -- difference that some import each other.
          --
          -- What the compiler does itself is all done on this thread, one
          -- module after another, and clang is run for the modules side by
          -- side: it takes nearly all of the time. Checking could not be
          -- shared out as it is. A definition is checked when it is first
          -- asked for, and is marked while that is done, so that one that
          -- needs itself is found. A second thread that asked for it
          -- meanwhile would be told of a loop that is not there.
          Object target -> do
            createDirectoryIfMissing True target
            let label = packageName (takeDirectory target) ++ " to native code"
                listed = target </> objectsName
            Status.status progress "Compiling" label
            -- What is listed is there and belongs together, so nothing is
            -- listed until all of it is made.
            stale <- doesFileExist listed
            if stale then removeFile listed else pure ()
            all <- stage1 debug all
            all <- stage2 debug all
            all <- checkWarned all
            all <- stage4 debug all
            let indexes = [length system .. length all - 1]
                units = Sequent.units indexes all
                names = [moduleName (Core.name (all Vector.! index)) | index <- indexes]
                lowered = [(AxCut.lowerUnit arities own, AxCut.lowerUnit arities shared) | Sequent.Unit {own, shared, arities} <- units]
            for_ units $ \Sequent.Unit {unshared} -> warn unshared
            warnChecked
            checkCycles (Map.unions (concat [[own, shared] | (own, shared) <- lowered]))
            Workers.sideBySide $ \start ->
              for_ (zip3 names units lowered) $ \(name, Sequent.Unit {lends}, (defined, shared)) -> do
                let source = target </> name ++ ".ll"
                emit source $
                  LLVM.generateUnit (machine lends) LLVM.Unit {defined, shared, start = Nothing}
                size <- getFileSize source
                start size $
                  callProcess "clang" $
                    [clangLevel, "-Wno-override-module"] ++ sections ++ ["-c", source, "-o", target </> name ++ ".o"]
            writeFile listed (unlines names)
            Status.finished progress label
          -- A package is the source of its modules, each where its name says,
          -- and what says which they are and how they are read. It is
          -- checked first: what is wrong with it is said here, and not to
          -- whoever uses it.
          Generate target -> do
            all <- stage1 debug all
            all <- stage2 debug all
            all <- checkWarned all
            let code = Vector.drop split all
            forceModules "Checking" show progress Semantic.name code
            let copy checked loaded = do
                  let file = target </> "header" </> Mangle.pathSys (Semantic.name checked) ++ ".hs"
                  createDirectoryIfMissing True (dropFileName file)
                  handle <- openFile file WriteMode
                  hSetEncoding handle utf8
                  Text.IO.hPutStr handle (contents loaded)
                  hClose handle
            zipWithM_ copy (toList code) (toList modules)
            let format checked = pack "\n" <> Mangle.pathListed (Semantic.name checked) <> pack ".hs"
                files = foldMap format code
                extensions = intercalate (pack ",") language
                meta = extensions <> pack ";" <> files
            createDirectoryIfMissing True target
            handle <- openFile (target </> "package") WriteMode
            hSetEncoding handle utf8
            Text.IO.hPutStr handle meta
            hClose handle
        -- The native pipeline takes the whole program, packages included.
        whole all = do
          all <- stage1 debug all
          all <- stage2 debug all
          all <- checkWarned all
          checkOwn all
          all <- stage4 debug all
          pure $ Sequent.complete Runtime.main all
        -- The modules that are not a package's, as a unit to be linked with
        -- the packages.
        unit all = do
          all <- stage1 debug all
          all <- stage2 debug all
          all <- checkWarned all
          checkOwn all
          all <- stage4 debug all
          pure $ Sequent.unit [length system .. length all - 1] all
        -- What native code is generated for.
        -- It is given which parameters each definition only reads.
        machine lends = inlining (examined (lent (reused base)))
          where
            inlining
              | optimization >= 2 = id
              | otherwise = LLVM.calling
            examined
              | checking = LLVM.checking
              | otherwise = id
            base
              | os == "mingw32" = LLVM.windows
              | otherwise = LLVM.arm64
            reused
              | reusing = id
              | otherwise = LLVM.withoutReuse
            lent
              | lending = LLVM.lending lends
              | otherwise = id
        -- How hard clang works on what it is given.
        clangLevel = "-O" ++ Prelude.show optimization
        -- What has the linker leave out the code that nothing reaches. Apple's
        -- linker can do it to any object. The others do it a section at a
        -- time, so there every function is given a section of its own.
        -- They also keep the mathematics the runtime uses apart from the
        -- rest of C's library, and have to be asked for it.
        -- Microsoft's linker is asked in its own words, and for the parts of
        -- Windows that the runtime's library uses.
        strip
          | os == "darwin" = ["-Wl,-dead_strip"]
          | os == "mingw32" =
              ["-Wl,/OPT:REF"] ++ map ("-l" ++) ["kernel32", "ntdll", "userenv", "ws2_32", "dbghelp", "synchronization"]
          | otherwise = ["-Wl,--gc-sections", "-lm"]
        sections
          | os == "darwin" = []
          | otherwise = ["-ffunction-sections", "-fdata-sections"]
        -- What a program's file is called, and the runtime's library.
        executable target
          | os == "mingw32" = target ++ ".exe"
          | otherwise = target
        library
          | os == "mingw32" = "hazy_runtime.lib"
          | otherwise = "libhazy_runtime.a"
        -- A program that is compiled to be checked is checked for values
        -- that could come to hold themselves first: see "AxCut.Cycles".
        checkCycles definitions
          | checking = refuseCycles (Cycles.findings definitions)
          | otherwise = pure ()
        -- Say where a value could come to hold itself, if it could
        -- anywhere, and stop there.
        refuseCycles found = case filter Cycles.faulty found of
          [] -> pure ()
          faults -> do
            for_ faults $ \finding -> hPutStrLn stderr $ "cycle: " ++ Cycles.describe finding
            hPutStrLn stderr $ Prelude.show (length faults) ++ " places where a value could come to hold itself"
            exitFailure
        -- Check every declaration of the program's own modules, as --check
        -- does, and not only what the program reaches: a type that nothing
        -- uses is still refused if it is wrong. What is checked is only
        -- worked out when it is wanted, so it is wanted here, by showing
        -- it. The packages' modules were checked when they were packed.
        checkOwn all = for_ (Vector.drop split all) $ \checked ->
          pure $! seq (length (Prelude.show checked)) ()
        -- Check the modules, keeping what checking warns of to say once
        -- they are checked through.
        checkWarned all = do
          (all, warnings) <- stage3 debug all
          writeIORef warned warnings
          pure all
        -- Say what checking warned of.
        warnChecked = do
          warnings <- readIORef warned
          for_ (Warning.arrange warnings) $ \warning -> Status.warning progress (Warning.describe warning)
        -- Tell of each value that is no longer shared with itself.
        warn unshared = for_ unshared $ \(Sequent.Unshared global local) ->
          Status.warning progress $
            concat
              [ "in ",
                dropWhile (== '@') (Runtime.showGlobal global),
                ", `",
                takeWhile (/= '%') (unpack local),
                "` refers to itself and uses variables of where it is defined. ",
                "So that nothing holds itself, it refers to a copy of itself, which is worked out again when it is first wanted. ",
                "Defined at the top of the module it would be worked out once."
              ]
        -- Run clang as the last thing the compiler does. Where a process
        -- can become another, it does, and what the compiler held is given
        -- back before clang starts: every module, which clang would otherwise
        -- have to make room beside. Windows has no such thing, and there
        -- clang is called and waited for, and then the compiler is done.
        finishWith done program arguments
          | os == "mingw32" = callProcess program arguments >> done
          | otherwise = do
              hFlush stdout
              hFlush stderr
              withCString program $ \name ->
                withMany withCString (program : arguments) $ \pointers ->
                  withArray0 nullPtr pointers $ \array -> do
                    _ <- execvp name array
                    ioError (userError ("could not run " ++ program))
        -- The objects of a package, one for each of its modules.
        packageObjects Package {root = directory} = do
          let native = directory </> "native"
              listed = native </> objectsName
          compiled <- doesFileExist listed
          if compiled
            then pure ()
            else do
              hPutStrLn stderr $ directory ++ " was not compiled to native code, which --native-object does"
              exitFailure
          names <- lines <$> readFile listed
          pure [native </> name ++ ".o" | name <- names]
        -- The file that says which objects a package has, beside them.
        objectsName = "objects"
        -- Where a program starts, lowered by itself.
        startProgram =
          Sequent.Program {definitions = Map.empty, entry = Sequent.start Runtime.main}
        -- Write some generated text to a file, to be compiled and to be read.
        emit file text = do
          handle <- openFile file WriteMode
          hSetEncoding handle utf8
          Text.Lazy.IO.hPutStr handle (Builder.toLazyText text)
          hClose handle
        -- What an interactive session asks of the compiler. The session's
        -- module comes after the packages and the files that were loaded.
        session parsed verified =
          Compiler
            { parses = \text -> unsafePerformIO $ do
                -- A parse error is thrown from pure code, so it has to be
                -- caught to be answered as a Bool. Nothing else is done here.
                parsed <- stage1 Normal (Vector.singleton (entered text))
                succeeded <$> attempt (pure $! length (Prelude.show parsed)),
              check = \files text -> do
                _ <- checked parsed verified files text
                pure (),
              core = checked parsed verified,
              stable = split
            }
        -- The Core of everything, with the errors of what is not a package's
        -- found: the same hack as forceModules, showing a module finds them.
        --
        -- The files that were loaded are the same from one entry to the
        -- next unless someone changed them. Their errors are looked for when
        -- they are first seen and when their text changes, and after that
        -- only the session's own module is gone through: of the rest, an
        -- entry pays for what it uses.
        checked parsed verified files text = do
          (texts, all) <- together parsed files text
          before <- readIORef verified
          let wanted
                | before == Just texts = Vector.drop (length all - 1) all
                | otherwise = Vector.drop split all
          () <- pure $! seq (length (Prelude.show wanted)) ()
          writeIORef verified (Just texts)
          pure all
        entered text = Root {extensions, name = Repl.source, contents = text}
        -- A file is read at every entry, so that a change to it is seen, but
        -- it is parsed again only if what was read is not what was parsed.
        together parsed files text = do
          loaded <- concat <$> traverse (loadModules extensions) files
          known <- readIORef parsed
          modules <- for loaded $ \file -> case Map.lookup (label file) known of
            Just (contents, modulex) | contents == source file -> pure modulex
            _ -> Vector.head <$> stage1 debug (Vector.singleton file)
          writeIORef parsed $ Map.fromList [(label file, (source file, modulex)) | (file, modulex) <- zip loaded modules]
          rest <- stage1 debug (Vector.singleton (entered text))
          all <- pure (parsedHeaders <> Vector.fromList modules <> rest)
          all <- stage2 debug all
          (all, _) <- stage3 debug all
          all <- stage4 debug all
          pure (map source loaded, all)
        label = \case
          Root {name} -> name
          Inner {name} -> name
        source = \case
          Root {contents} -> contents
          Inner {contents} -> contents
        -- The packages are parsed once for a whole session. Nothing of a
        -- module is parsed until it is looked at, and then it stays parsed.
        parsedHeaders = unsafePerformIO (stage1 Normal headers)
        attempt :: IO a -> IO (Either HazyError a)
        attempt action = (Right <$> action) `catch` (pure . Left)
        succeeded = either (const False) (const True)
        noFail = do
          putStrLn "Code didn't fail"
          exitFailure
    case failure of
      Attempt
        | Normal <- debug -> catch run Error.fail
        | Debug <- debug -> run
      Expect error
        | Just typex <- Map.lookup error Error.types ->
            catch (run >> noFail) (Error.allow typex)
        | otherwise -> do
            putStrLn $ "Unknown error type: " ++ error
            exitFailure


-- |
-- Become another program, with its name and arguments. It gives back only
-- if it could not.
foreign import ccall unsafe "execvp" execvp :: CString -> Ptr CString -> IO CInt
