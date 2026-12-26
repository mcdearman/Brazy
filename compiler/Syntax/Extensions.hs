{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The language extension table
module Syntax.Extensions (Extensions (..), haskell2010, hazy) where

data Extensions = Extensions
  { implicitPrelude :: !Bool,
    stableImports :: !Bool,
    unorderedRecords :: !Bool,
    constructorFields :: !Bool,
    permissiveUpdates :: !Bool,
    postfixOperators :: !Bool,
    hygienicHiding :: !Bool,
    -- | ST arrows, @a -[s]> b@.
    regions :: !Bool,
    -- | Whether a definition with no signature is generalized over a type
    -- that something is required of, as the report has it for functions.
    constrainedGeneralisation :: !Bool,
    -- | Names and numbers that end in @#@s, @Int#@ and @3#@, as GHC's
    -- @MagicHash@ has them.
    magicHash :: !Bool,
    -- | A declaration that starts with @struct@ declares a struct, and one
    -- that starts with @struct#@ an unboxed struct.
    structDeclarations :: !Bool,
    -- | A @!@ written straight before what follows it is a bang, as in a
    -- bang pattern, @f !x = x@.
    bangPatterns :: !Bool,
    -- | Linear arrows, @a %1 -> b@, which are checked.
    linearTypes :: !Bool,
    -- | Functions written @inline f@, which are put where they are used.
    inlineFunctions :: !Bool,
    -- | Parameters named in a signature's context,
    -- @f :: forall a. (Num a, x :: a). a@.
    schemeParameters :: !Bool
  }
  deriving (Show)

haskell2010 :: Extensions
haskell2010 =
  Extensions
    { implicitPrelude = True,
      stableImports = False,
      unorderedRecords = False,
      constructorFields = False,
      permissiveUpdates = False,
      postfixOperators = False,
      hygienicHiding = False,
      regions = False,
      constrainedGeneralisation = True,
      magicHash = False,
      structDeclarations = False,
      bangPatterns = False,
      linearTypes = False,
      inlineFunctions = False,
      schemeParameters = False
    }

hazy :: Extensions
hazy =
  Extensions
    { implicitPrelude = True,
      stableImports = False,
      unorderedRecords = False,
      constructorFields = True,
      permissiveUpdates = True,
      postfixOperators = True,
      hygienicHiding = True,
      regions = False,
      constrainedGeneralisation = True,
      magicHash = False,
      structDeclarations = False,
      bangPatterns = True,
      linearTypes = False,
      inlineFunctions = False,
      schemeParameters = False
    }
