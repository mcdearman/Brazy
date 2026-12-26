-- |
-- The lexer
module Syntax.Lexer
  ( Lexer (..),
    lexer,
    location,
    Lexeme (..),
    formatLexeme,
    Qualifiers (..),
    FullQualifiers (..),
    toQualifiers,
    VariableIdentifier,
    variableIdentifier,
    runVariableIdentifier,
    ConstructorIdentifier,
    constructorIdentifier,
    operatorType,
    runConstructorIdentifier,
    VariableSymbol,
    variableSymbol,
    runVariableSymbol,
    ConstructorSymbol,
    constructorSymbol,
    runConstructorSymbol,
    Category,
    lex,
    Toggle,
    toggles,
    toggle,
    extend,
    legalChar,
  )
where

import qualified Control.Applicative as Applicative (some)
import Control.Arrow (first)
import Data.Char (chr, isAlphaNum, isLower, isPrint, isUpper, showLitChar)
import qualified Data.Char as Char (isSymbol)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (catMaybes)
import Data.Ord (Down (..))
import Data.Ratio ((%))
import Data.String (IsString)
import qualified Data.String as IsString (fromString)
import Data.Text (Text, pack)
import qualified Data.Text as Text
import Data.Text.Lazy (toStrict)
import Data.Text.Lazy.Builder (Builder, fromString, fromText)
import qualified Data.Text.Lazy.Builder as Builder
import Error (cannotTurnoffExtension)
import qualified Error as Strings
import Syntax.Extensions (Extensions (..), haskell2010)
import Syntax.ParserCombinator
  ( Bind (Fail, Parse),
    Parser,
    Position,
    Source (..),
    Stream (..),
    asum,
    char,
    column,
    digit,
    empty,
    eof,
    hexDigit,
    internal,
    line,
    many,
    newline,
    octDigit,
    optional,
    parse,
    position,
    satify,
    satifyBind,
    single,
    spaces,
    startStream,
    step,
    string,
    stringIgnoreCase,
    try,
    (<**>),
    (<|>),
  )
import Syntax.StringLiteral (StringLiteral)
import qualified Syntax.StringLiteral as StringLiteral
import Prelude hiding (lex)

infixl 5 :., :.., :-., :=., :-:, :=:

data Lexeme
  = !Qualifiers :-. !VariableIdentifier
  | !Qualifiers :=. !ConstructorIdentifier
  | !Qualifiers :-: !VariableSymbol
  | !Qualifiers :=: !ConstructorSymbol
  | Integer !Integer
  | Float !Rational
  | -- | A number written with a @#@ after it, @3#@: an @Int#@.
    UnboxedInteger !Integer
  | -- | A number written with a point and @##@ after it, @2.5##@: a
    -- @Double#@.
    UnboxedFloat !Rational
  | Char !Char
  | String !StringLiteral
  | OpenParen
  | CloseParen
  | Comma
  | Semicolon
  | OpenBracket
  | CloseBracket
  | Backtick
  | OpenBrace
  | CloseBrace
  | Tick
  | Case
  | Class
  | Data
  | Default
  | Deriving
  | Else
  | Foreign
  | If
  | Import
  | In
  | Infix
  | Infixl
  | Infixr
  | Instance
  | Module
  | Newtype
  | Then
  | Type
  | Underscore
  | Let
  | Where
  | Do
  | Of
  | DotDot
  | Colon
  | ColonColon
  | Equal
  | Backslash
  | Bar
  | LeftArrow
  | RightArrow
  | At
  | Tilde
  | -- | A @!@ written before what it is of, as in a bang pattern.
    Bang
  | -- | The @-[@ that opens the region of an ST arrow, @a -[s]> b@, where
    -- the @Regions@ extension is on.
    OpenRegionArrow
  | -- | The @]>@ that closes it.
    CloseRegionArrow
  | -- | The @struct@ that starts the declaration of a struct, where the
    -- @StructDeclarations@ extension is on.
    Struct
  | -- | The @struct#@ that starts the declaration of an unboxed struct,
    -- where the @StructDeclarations@ and @MagicHash@ extensions are on.
    UnboxedStruct
  | -- | The @%1 ->@ of a linear function, @a %1 -> b@, or GHC's @⊸@ for
    -- it, where the @LinearTypes@ extension is on.
    LinearArrow
  | -- | The @%@ before any other multiplicity written on an arrow, as in
    -- @a %m -> b@ or @a %Many -> b@, where the @LinearTypes@ extension is
    -- on.
    Multiplying
  | -- | The @inline@ that starts the declaration of inline functions, where
    -- the @InlineFunctions@ extension is on.
    Inline
  | ThickArrow
  | Unordered
  | Fields
  | Builtin
  | ClosePragma
  deriving (Eq, Show)

data Language
  = Haskell2010
  deriving (Show, Bounded, Enum)

data Extension
  = BangPatterns
  | DataKinds
  | DoAndIfThenElse
  | EmptyCase
  | EmptyDataDecls
  | FieldSelectors
  | GADTs
  | GADTSyntax
  | ExplicitForAll
  | ImplicitPrelude
  | LambdaCase
  | MonomorphismRestriction
  | MonoLocalBinds
  | MultilineStrings
  | MultiwayIf
  | NamedFieldPuns
  | NegativeLiterals
  | PatternGuards
  | ScopedTypeVariables
  | StandaloneKindSignatures
  | StarIsType
  | TraditionalRecordSyntax
  | TypeOperators
  | ExtendedLocalDeclarations
  | ExtendedFunctionBindings
  | ExtendedImportDeclarations
  | OfGuardBlocks
  | StableImports
  | UnorderedRecords
  | ConstructorFields
  | LevityPolymorphicFields
  | PermissiveUpdates
  | PostfixOperators
  | HygienicHiding
  | Regions
  | ConstrainedGeneralisation
  | MagicHash
  | StructDeclarations
  | LinearTypes
  | InlineFunctions
  | SchemeParameters
  deriving (Show, Bounded, Enum)

data Toggle
  = Language !Position !Language
  | Extension !Position !Extension
  | NoExtension !Position !Extension
  deriving (Show)

extend :: Extensions -> Toggle -> Extensions
extend extension = \case
  Language _ language -> case language of
    Haskell2010 -> haskell2010
  Extension _ additional -> case additional of
    ImplicitPrelude -> extension {implicitPrelude = True}
    StableImports -> extension {stableImports = True}
    UnorderedRecords -> extension {unorderedRecords = True}
    ConstructorFields -> extension {constructorFields = True}
    PermissiveUpdates -> extension {permissiveUpdates = True}
    PostfixOperators -> extension {postfixOperators = True}
    HygienicHiding -> extension {hygienicHiding = True}
    Regions -> extension {regions = True}
    ConstrainedGeneralisation -> extension {constrainedGeneralisation = True}
    MagicHash -> extension {magicHash = True}
    StructDeclarations -> extension {structDeclarations = True}
    BangPatterns -> extension {bangPatterns = True}
    LinearTypes -> extension {linearTypes = True}
    InlineFunctions -> extension {inlineFunctions = True}
    SchemeParameters -> extension {schemeParameters = True}
    _ -> extension
  NoExtension position removal -> case removal of
    ImplicitPrelude -> extension {implicitPrelude = False}
    StableImports -> extension {stableImports = False}
    UnorderedRecords -> extension {unorderedRecords = False}
    ConstructorFields -> extension {constructorFields = False}
    PermissiveUpdates -> extension {permissiveUpdates = False}
    PostfixOperators -> extension {postfixOperators = False}
    HygienicHiding -> extension {hygienicHiding = False}
    Regions -> extension {regions = False}
    ConstrainedGeneralisation -> extension {constrainedGeneralisation = False}
    MagicHash -> extension {magicHash = False}
    StructDeclarations -> extension {structDeclarations = False}
    BangPatterns -> extension {bangPatterns = False}
    LinearTypes -> extension {linearTypes = False}
    InlineFunctions -> extension {inlineFunctions = False}
    SchemeParameters -> extension {schemeParameters = False}
    extension -> cannotTurnoff extension
    where
      cannotTurnoff = cannotTurnoffExtension position . formatExtension

class Format e where
  format :: e -> Builder
  format = fromText . formatText
  formatText :: e -> Text
  formatText = toStrict . Builder.toLazyText . format

formatLexeme :: Lexeme -> Builder
formatLexeme = format

formatExtension :: Extension -> Builder
formatExtension = fromString . show

instance Format Lexeme where
  format = \case
    qualifiers :-. name -> format qualifiers <> format name
    qualifiers :=. name -> format qualifiers <> format name
    qualifiers :-: name -> format qualifiers <> format name
    qualifiers :=: name -> format qualifiers <> format name
    Integer value -> fromString (show value)
    Float value -> fromString (show value)
    UnboxedInteger value -> fromString (show value) <> fromString "#"
    UnboxedFloat value -> fromString (show value) <> fromString "##"
    Char value ->
      mconcat
        [ Builder.singleton '\'',
          character value,
          Builder.singleton '\''
        ]
    String value ->
      mconcat
        [ Builder.singleton '"',
          foldMap character $ StringLiteral.unpack value,
          Builder.singleton '"'
        ]
    Unordered -> fromString "{-# UNORDEREDRECORDS"
    Builtin -> fromString "{-# BUILTIN"
    ClosePragma -> fromString "#-}"
    value -> fromText (formatText value)
    where
      character char = fromString $ showLitChar char ""
  formatText = \case
    OpenParen -> pack "("
    CloseParen -> pack ")"
    Comma -> pack ","
    Semicolon -> pack ";"
    OpenBracket -> pack "["
    CloseBracket -> pack "]"
    Backtick -> pack "`"
    OpenBrace -> pack "{"
    CloseBrace -> pack "}"
    Tick -> pack "'"
    Case -> pack "case"
    Class -> pack "class"
    Data -> pack "data"
    Default -> pack "default"
    Deriving -> pack "deriving"
    Else -> pack "else"
    Foreign -> pack "foreign"
    If -> pack "if"
    Import -> pack "import"
    In -> pack "in"
    Infix -> pack "infix"
    Infixl -> pack "infixl"
    Infixr -> pack "infixr"
    Instance -> pack "instance"
    Module -> pack "module"
    Newtype -> pack "newtype"
    Then -> pack "then"
    Type -> pack "type"
    Underscore -> pack "_"
    Let -> pack "let"
    Where -> pack "where"
    Do -> pack "do"
    Of -> pack "of"
    DotDot -> pack ".."
    Colon -> pack ":"
    ColonColon -> pack "::"
    Equal -> pack "="
    Backslash -> pack "\\"
    Bar -> pack "|"
    LeftArrow -> pack "<-"
    RightArrow -> pack "->"
    At -> pack "@"
    Tilde -> pack "~"
    Bang -> pack "!"
    OpenRegionArrow -> pack "-["
    CloseRegionArrow -> pack "]>"
    Struct -> pack "struct"
    UnboxedStruct -> pack "struct#"
    LinearArrow -> pack "%1 ->"
    Multiplying -> pack "%"
    Inline -> pack "inline"
    ThickArrow -> pack "=>"
    value -> toStrict $ Builder.toLazyText $ format value

data Qualifiers
  = Local
  | !Qualifiers :. !Category
  deriving (Eq, Ord, Show)

instance Format Qualifiers where
  format = \case
    Local -> mempty
    qualifiers :. name -> mconcat [format qualifiers, format name, Builder.singleton '.']

data FullQualifiers = !Qualifiers :.. !Category
  deriving (Eq, Ord, Show)

instance Format FullQualifiers where
  format (qualifiers :.. name) = mconcat [format qualifiers, format name, Builder.singleton '.']

toQualifiers (qualifiers :.. name) = qualifiers :. name

newtype VariableIdentifier = VariableIdentifier' Text
  deriving (Eq, Ord)

runVariableIdentifier :: VariableIdentifier -> Text
runVariableIdentifier (VariableIdentifier' name) = name

variableIdentifier :: Text -> VariableIdentifier
variableIdentifier = parse (flip seq <$> varid True <*> eof) . startStream internal

instance Show VariableIdentifier where
  showsPrec fixity (VariableIdentifier' text) = showsPrec fixity text

instance IsString VariableIdentifier where
  fromString = variableIdentifier . pack

instance Format VariableIdentifier where
  formatText (VariableIdentifier' name) = name

newtype ConstructorIdentifier = ConstructorIdentifier' Text
  deriving (Eq, Ord)

runConstructorIdentifier :: ConstructorIdentifier -> Text
runConstructorIdentifier (ConstructorIdentifier' name) = name

-- |
-- The name of a type operator, @:+:@ or @+@, kept as the name of a type is:
-- what it is written as.
operatorType :: Text -> ConstructorIdentifier
operatorType = ConstructorIdentifier'

constructorIdentifier :: Text -> ConstructorIdentifier
constructorIdentifier = parse (flip seq <$> conid True <*> eof) . startStream internal

instance Show ConstructorIdentifier where
  showsPrec fixity (ConstructorIdentifier' text) = showsPrec fixity text

instance IsString ConstructorIdentifier where
  fromString = constructorIdentifier . pack

instance Format ConstructorIdentifier where
  formatText (ConstructorIdentifier' name) = name

newtype VariableSymbol = VariableSymbol' Text
  deriving (Eq, Ord)

runVariableSymbol :: VariableSymbol -> Text
runVariableSymbol (VariableSymbol' name) = name

variableSymbol :: Text -> VariableSymbol
variableSymbol = parse (flip seq <$> varsym <*> eof) . startStream internal

instance Show VariableSymbol where
  showsPrec fixity (VariableSymbol' text) = showsPrec fixity text

instance IsString VariableSymbol where
  fromString = variableSymbol . pack

instance Format VariableSymbol where
  formatText (VariableSymbol' name) = name

newtype ConstructorSymbol = ConstructorSymbol' Text
  deriving (Eq, Ord)

runConstructorSymbol :: ConstructorSymbol -> Text
runConstructorSymbol (ConstructorSymbol' name) = name

constructorSymbol :: Text -> ConstructorSymbol
constructorSymbol = parse (flip seq <$> consym <*> eof) . startStream internal

instance Show ConstructorSymbol where
  showsPrec fixity (ConstructorSymbol' text) = showsPrec fixity text

instance IsString ConstructorSymbol where
  fromString = constructorSymbol . pack

instance Format ConstructorSymbol where
  formatText (ConstructorSymbol' name) = name

type Category = ConstructorIdentifier

reservedIdRelation :: [(Text, Lexeme)]
reservedIdRelation = sortOn (Down . Text.length . fst) $ [(formatText token, token) | token <- tokens]
  where
    tokens =
      [ Case,
        Class,
        Data,
        Default,
        Deriving,
        Else,
        Foreign,
        If,
        Import,
        In,
        Infix,
        Infixl,
        Infixr,
        Instance,
        Module,
        Newtype,
        Then,
        Type,
        Underscore,
        Let,
        Where,
        Do,
        Of
      ]

reservedSymRelation :: [(Text, Lexeme)]
reservedSymRelation = sortOn (Down . Text.length . fst) $ [(formatText token, token) | token <- tokens]
  where
    tokens =
      [ DotDot,
        Colon,
        ColonColon,
        Equal,
        Backslash,
        Bar,
        LeftArrow,
        RightArrow,
        At,
        Tilde,
        ThickArrow
      ]

specialRelation :: [(Text, Lexeme)]
specialRelation = sortOn (Down . Text.length . fst) $ [(formatText token, token) | token <- tokens]
  where
    tokens =
      [ OpenParen,
        CloseParen,
        Comma,
        Semicolon,
        OpenBracket,
        CloseBracket,
        Backtick,
        OpenBrace,
        CloseBrace,
        Tick,
        ClosePragma
      ]

showRelation :: (Show a, Bounded a, Enum a) => [(Text, a)]
showRelation = sortOn (Down . Text.length . fst) $ [(pack $ show token, token) | token <- [minBound ..]]

languageRelation :: [(Text, Language)]
languageRelation = showRelation

extensionRelation :: [(Text, Extension)]
extensionRelation = showRelation

noExtensionRelation :: [(Text, Extension)]
noExtensionRelation = [(pack "No" <> text, token) | (text, token) <- extensionRelation]

escapeRelation :: [(Text, Char)]
escapeRelation =
  sortOn
    (Down . Text.length . fst)
    $ map
      (first pack)
      [ ("a", '\a'),
        ("b", '\b'),
        ("f", '\f'),
        ("n", '\n'),
        ("r", '\r'),
        ("t", '\t'),
        ("v", '\v'),
        ("\\", '\\'),
        ("\"", '"'),
        ("'", '\''),
        ("NUL", '\NUL'),
        ("SOH", '\SOH'),
        ("STX", '\STX'),
        ("ETX", '\ETX'),
        ("EOT", '\EOT'),
        ("ENQ", '\ENQ'),
        ("ACK", '\ACK'),
        ("BEL", '\BEL'),
        ("BS", '\BS'),
        ("HT", '\HT'),
        ("LF", '\LF'),
        ("VT", '\VT'),
        ("FF", '\FF'),
        ("CR", '\CR'),
        ("SO", '\SO'),
        ("SI", '\SI'),
        ("DLE", '\DLE'),
        ("DC1", '\DC1'),
        ("DC2", '\DC2'),
        ("DC3", '\DC3'),
        ("DC4", '\DC4'),
        ("NAK", '\NAK'),
        ("SYN", '\SYN'),
        ("ETB", '\ETB'),
        ("CAN", '\CAN'),
        ("EM", '\EM'),
        ("SUB", '\SUB'),
        ("ESC", '\ESC'),
        ("FS", '\FS'),
        ("GS", '\GS'),
        ("RS", '\RS'),
        ("US", '\US'),
        ("SP", '\SP'),
        ("DEL", '\DEL'),
        ("^A", '\^A'),
        ("^B", '\^B'),
        ("^C", '\^C'),
        ("^D", '\^D'),
        ("^E", '\^E'),
        ("^F", '\^F'),
        ("^G", '\^G'),
        ("^H", '\^H'),
        ("^I", '\^I'),
        ("^J", '\^J'),
        ("^K", '\^K'),
        ("^L", '\^L'),
        ("^M", '\^M'),
        ("^N", '\^N'),
        ("^O", '\^O'),
        ("^P", '\^P'),
        ("^Q", '\^Q'),
        ("^R", '\^R'),
        ("^S", '\^S'),
        ("^T", '\^T'),
        ("^U", '\^U'),
        ("^V", '\^V'),
        ("^W", '\^W'),
        ("^X", '\^X'),
        ("^Y", '\^Y'),
        ("^Z", '\^Z'),
        ("^@", '\^@'),
        ("^[", '\^['),
        ("^\\", '\^\'),
        ("^]", '\^]'),
        ("^^", '\^^'),
        ("^_", '\^_')
      ]

reservedIdMap :: Map Text Lexeme
reservedIdMap = Map.fromList reservedIdRelation

reservedSymMap :: Map Text Lexeme
reservedSymMap = Map.fromList reservedSymRelation

isSymbol :: Char -> Bool
isSymbol letter = notSpecial && (specific || unicode)
  where
    notSpecial = all (/= Text.singleton letter) (map fst specialRelation)
    specific = elem letter "!#$%&*?./<=>?@\\^|-~:"
    unicode = Char.isSymbol letter

special :: Parser Stream Lexeme
special = asum $ map match specialRelation
  where
    match (special, token) = token <$ string special

reserved :: Parser Stream Lexeme
reserved = keys <|> syms
  where
    keys = asum $ map match reservedIdRelation
    syms = asum $ map match reservedSymRelation
    match (reserved, token) = token <$ string reserved

legalChar :: Char -> Bool
legalChar letter =
  or
    [ isAlphaNum letter,
      letter == '_',
      letter == '\''
    ]

-- |
-- The name an identifier starts with: its letters, and, where the
-- @MagicHash@ extension is on, any @#@s straight after them, as GHC has it,
-- so that @Int#@ and @x#@ are names. Where it is off, @a#b@ is the operator
-- @#@ between two names, as the report has it. The names the compiler
-- itself makes may always end in @#@s.
named :: Bool -> Text -> Text
named hashes stream
  | hashes = letters <> Text.takeWhile (== '#') (Text.drop (Text.length letters) stream)
  | otherwise = letters
  where
    letters = Text.takeWhile legalChar stream

varid :: Bool -> Parser Stream VariableIdentifier
varid hashes = satifyBind Strings.variableIdentifier pop
  where
    pop Stream {location, stream} = case Text.uncons stream of
      Just (letter, _)
        | isLower letter || letter == '_',
          Map.notMember name reservedIdMap ->
            Parse
              value
              Stream
                { location = Text.foldl step location name,
                  stream = Text.drop (fromIntegral $ Text.length name) stream
                }
        where
          value = VariableIdentifier' name
          name = named hashes stream
      _ -> Fail

conid :: Bool -> Parser Stream ConstructorIdentifier
conid hashes = satifyBind Strings.constructorIdentifier pop
  where
    pop Stream {location, stream} = case Text.uncons stream of
      Just (letter, _)
        | isUpper letter ->
            Parse
              value
              Stream
                { location = Text.foldl step location name,
                  stream = Text.drop (fromIntegral $ Text.length name) stream
                }
        where
          value = ConstructorIdentifier' name
          name = named hashes stream
      _ -> Fail

varsym :: Parser Stream VariableSymbol
varsym = satifyBind Strings.variableSymbol pop
  where
    pop Stream {location, stream} = case Text.uncons stream of
      Just (':', _) -> Fail
      Just (letter, _)
        | isSymbol letter,
          not $ dashes name,
          Map.notMember name reservedSymMap ->
            Parse
              value
              Stream
                { location = Text.foldl step location name,
                  stream = Text.drop (fromIntegral $ Text.length name) stream
                }
        where
          value = VariableSymbol' name
          name = Text.takeWhile isSymbol stream
          dashes string | string == pack "--" = True
          dashes string | Just ('-', cs) <- Text.uncons string = dashes cs
          dashes _ = False
      _ -> Fail

consym :: Parser Stream ConstructorSymbol
consym = satifyBind Strings.constructorSymbol pop
  where
    pop Stream {location, stream} = case Text.uncons stream of
      Just (':', _)
        | Map.notMember name reservedSymMap ->
            Parse
              value
              Stream
                { location = Text.foldl step location name,
                  stream = Text.drop (fromIntegral $ Text.length name) stream
                }
        where
          value = ConstructorSymbol' name
          name = Text.takeWhile isSymbol stream
      _ -> Fail

identifier :: Bool -> Parser Stream Lexeme
identifier hashes = ($ []) <$> identifier
  where
    identifier :: Parser Stream ([Category] -> Lexeme)
    identifier =
      asum
        [ varid' <$> varid hashes,
          conid' <$> conid hashes <*> property,
          varsym' <$> varsym,
          consym' <$> consym
        ]
      where
        qualify path = foldl (:.) Local (reverse path)
        varid' name path = qualify path :-. name
        conid' name Nothing path = qualify path :=. name
        conid' name (Just run) path = run (name : path)
        varsym' name path = qualify path :-: name
        consym' name path = qualify path :=: name
        property = optional (try (char '.' *> identifier))

number :: Bool -> Parser Stream Lexeme
number magic = (try nondecimal <|> read <$> number <**> postfix) <**> hashes
  where
    -- A number at an unboxed type, where the @MagicHash@ extension is on:
    -- @3#@ is an @Int#@ and @2.5##@ a @Double#@.
    hashes
      | magic = asum [try floating, try integral, pure id]
      | otherwise = pure id
      where
        floating = unboxedFloat <$ string (pack "##")
        integral = unboxedInteger <$ char '#'
        unboxedFloat = \case
          Float value -> UnboxedFloat value
          lexeme -> lexeme
        unboxedInteger = \case
          Integer value -> UnboxedInteger value
          lexeme -> lexeme
    number :: Parser Stream String
    number = Applicative.some digit
    nondecimal = parse <$> char '0' <*> asum nonbinary
      where
        nonbinary =
          [ (:) <$> asum (map char "oO") <*> Applicative.some octDigit,
            (:) <$> asum (map char "xX") <*> Applicative.some hexDigit
          ]
        parse _ digits = Integer $ read ('0' : digits)
    exponent = try $ parse <$> char 'e' <*> sign <*> (read <$> number)
      where
        parse _ sign number = case sign of
          Just False -> 1 / 10 ^ number
          _ -> 10 ^ number
        sign = optional (True <$ char '+' <|> False <$ char '-')
    postfix = try rational <|> try raised <|> plain
      where
        rational = parse <$> char '.' <*> number <*> (exponent <|> pure 1)
          where
            parse _ decimal power base =
              Float $ (base % 1 + read decimal % 10 ^ length decimal) * power
        raised = parse <$> exponent
          where
            parse power base = Float $ (base % 1) * power
        plain = pure Integer

escape :: (Char -> a) -> Parser Stream a -> Parser Stream a
escape lift gap = char '\\' *> asum [gap, literals, decimal, octal, hexadecimal]
  where
    literals = asum [lift token <$ string escape | (escape, token) <- escapeRelation]
    decimal = lift . chr . read <$> Applicative.some digit
    octal = lift . chr . read . ("0o" ++) <$> (char 'o' *> Applicative.some octDigit)
    hexadecimal = lift . chr . read . ("0x" ++) <$> (char 'x' *> Applicative.some hexDigit)

textual :: (Char -> Bool) -> Parser Stream Char
textual end = satify Strings.stringCharacter (\letter -> isPrint letter && end letter)

charText :: Parser Stream Lexeme
charText = char '\'' *> letter <* char '\''
  where
    letter = Char <$> (escape id empty <|> textual (/= '\''))

stringText :: Parser Stream Lexeme
stringText = char '"' *> string <* char '"'
  where
    string = String . StringLiteral.pack . catMaybes <$> many (escape Just gap <|> Just <$> textual (/= '"'))
    gap = ampersand <|> blanks
    ampersand = Nothing <$ char '&'
    blanks = Nothing <$ spaces <* char '\\'

data Multiline
  = Bare !Char !Multiline
  | Escape !Char !Multiline
  | Gap !Multiline
  | Stop
  deriving (Show)

reverseMulti :: Multiline -> Multiline
reverseMulti = go Stop
  where
    go accumulate = \case
      Stop -> accumulate
      Bare char multi -> go (Bare char accumulate) multi
      Escape char multi -> go (Escape char accumulate) multi
      Gap multi -> go (Gap accumulate) multi

splitMulti :: Multiline -> NonEmpty Multiline
splitMulti = go (Stop :| [])
  where
    go (head :| tail) = \case
      Bare '\n' multi -> go (Stop :| reverseMulti head : tail) multi
      Bare char multi -> go (Bare char head :| tail) multi
      Escape char multi -> go (Escape char head :| tail) multi
      Gap multi -> go (Gap head :| tail) multi
      Stop -> NonEmpty.reverse (reverseMulti head :| tail)

leadingTabs :: Multiline -> Multiline
leadingTabs = go 0
  where
    go column = \case
      Bare '\t' multi -> go (column + 8 - (column `rem` 8)) multi
      Bare ' ' multi -> go (column + 1) multi
      multi -> pad column
        where
          pad 0 = multi
          pad n = Bare ' ' $ pad (n - 1)

removePrefix :: NonEmpty Multiline -> NonEmpty Multiline
removePrefix (head :| tail) = (head :| map remove tail)
  where
    allWhite = \case
      Bare ' ' multi -> allWhite multi
      Stop -> True
      _ -> False

    commonPrefix = minimum $ map prefix $ filter (not . allWhite) tail
      where
        prefix = \case
          Bare ' ' multi -> 1 + prefix multi
          _ -> 0

    remove multi
      | allWhite multi = Stop
      | otherwise = drop commonPrefix multi
      where
        drop 0 multi = multi
        drop n (Bare ' ' multi) = drop (n - 1) multi
        drop _ _ = error "bad leading prefix"

joinMulti :: NonEmpty Multiline -> Multiline
joinMulti = go Stop
  where
    go accumulate = \case
      Bare char multi :| next -> go (Bare char accumulate) (multi :| next)
      Escape char multi :| next -> go (Escape char accumulate) (multi :| next)
      Gap multi :| next -> go (Gap accumulate) (multi :| next)
      Stop :| (head : tail) -> go (Bare '\n' accumulate) (head :| tail)
      Stop :| [] -> reverseMulti accumulate

stripMulti :: Multiline -> Multiline
stripMulti = \case
  Bare '\n' multi -> go Stop multi
  multi -> go Stop multi
  where
    go accumulate = \case
      Bare '\n' Stop -> reverseMulti accumulate
      Stop -> reverseMulti accumulate
      Bare char multi -> go (Bare char accumulate) multi
      Escape char multi -> go (Escape char accumulate) multi
      Gap multi -> go (Gap accumulate) multi

processMulti :: Multiline -> Multiline
processMulti = stripMulti . joinMulti . removePrefix . fmap leadingTabs . splitMulti

unpackMulti :: Multiline -> String
unpackMulti = \case
  Bare char multi -> char : unpackMulti multi
  Escape char multi -> char : unpackMulti multi
  Gap multi -> unpackMulti multi
  Stop -> ""

multilineText :: Parser Stream Lexeme
multilineText = String . process <$ string (pack "\"\"\"") <*> raw
  where
    process = StringLiteral.pack . unpackMulti . processMulti
    raw =
      asum
        [ Stop <$ string (pack "\"\"\""),
          escape Escape gap <*> raw,
          Bare <$> ('\n' <$ newline) <*> raw,
          Bare <$> textual (const True) <*> raw
        ]
    gap = Gap <$ char '&' <|> Gap <$ spaces <* char '\\'

-- |
-- A lexeme, with names and numbers that end in @#@s where the flag, the
-- @MagicHash@ extension, says.
lexeme :: Bool -> Parser Stream Lexeme
lexeme hashes =
  asum
    [ try charText,
      special,
      number hashes,
      identifier hashes,
      reserved,
      multilineText,
      stringText
    ]

lex :: String -> Lexeme
lex = parse (flip seq <$> lexeme True <*> eof) . startStream internal . pack

instance IsString Lexeme where
  fromString = lex

data Premarked
  = Premark !Position !Lexeme !Position Premarked
  | Predone !Position
  deriving (Show)

-- |
-- The @!@s that are bangs, as GHC tells them apart: one that is written
-- straight before what follows it, and not straight after what comes before
-- it, unless that opens something or comes between things. Any other is
-- the operator. So @f !x = x@ has a bang pattern, and @a ! b@ and @a!b@ are
-- the operator.
bangs :: Premarked -> Premarked
bangs = go Nothing
  where
    go before = \case
      Predone position -> Predone position
      Premark start lexeme end rest ->
        let bang =
              lexeme == operator
                && spaced before start
                && tight end rest
         in Premark start (if bang then Bang else lexeme) end (go (Just (end, lexeme)) rest)
    operator = Local :-: VariableSymbol' (pack "!")
    -- Whether nothing is written just before, or what is opens something.
    spaced before start = case before of
      Nothing -> True
      Just (end, lexeme) ->
        not (same end start)
          || lexeme `elem` [OpenParen, OpenBracket, OpenBrace, Comma, Semicolon]
    -- Whether what follows is written straight after, and is not closing.
    tight end = \case
      Premark start next _ _ ->
        same end start && next `notElem` [CloseParen, CloseBracket, CloseBrace, Comma, Semicolon]
      Predone _ -> False
    same one other = line one == line other && column one == column other

comment, ncomment, ncommentBody :: Parser Stream ()
comment = try (dashes *> body)
  where
    dashes = char '-' *> char '-' *> many (char '-')
    body = newline <|> eof <|> satify Strings.nonSymbol (not . isSymbol) *> line
    line = newline <|> eof <|> single *> line
ncomment = () <$ string (pack "{-") *> ncommentBody
ncommentBody = finish <|> nested <|> pass
  where
    nested = string (pack "{-") *> ncommentBody *> ncommentBody
    pass = single *> ncommentBody
    finish = () <$ string (pack "-}")

header :: Parser Stream [Toggle]
header =
  asum
    [ spaces *> header,
      comment *> header,
      pragma,
      ncomment *> header,
      pure []
    ]
  where
    pragma = string (pack "{-#") *> (spaces <|> pure ()) *> body
    body = (++) <$> known <*> header <|> ncommentBody *> header
    known = symbol *> toggles <* string (pack "#-}")
    symbol = stringIgnoreCase (pack "language_hazy") <|> stringIgnoreCase (pack "language")

toggles :: Parser Stream [Toggle]
toggles =
  asum
    [ spaces *> toggles,
      (:) <$> toggle <*> next
    ]
  where
    next =
      asum
        [ spaces *> next,
          string (pack ",") *> toggles,
          pure []
        ]

toggle :: Parser Stream Toggle
toggle =
  asum
    [ Language <$> position <*> language,
      Extension <$> position <*> extension,
      NoExtension <$> position <*> noExtension
    ]
  where
    language = asum [token <$ string text | (text, token) <- languageRelation]
    extension = asum [token <$ string text | (text, token) <- extensionRelation]
    noExtension = asum [token <$ string text | (text, token) <- noExtensionRelation]

premarked :: Bool -> Parser Stream Premarked
premarked hashes =
  asum
    [ spaces *> rest,
      comment *> rest,
      pragma,
      ncomment *> rest,
      token,
      done
    ]
  where
    rest = premarked hashes
    pragma = position <* string (pack "{-#") <* (spaces <|> pure ()) <**> body
    body = known <|> const <$ ncommentBody <*> rest
    known =
      asum
        [ record <$> (stringIgnoreCase (pack "unorderedrecords") *> position) <*> rest,
          fields <$> (stringIgnoreCase (pack "constructorfields") *> position) <*> rest,
          builtin <$> (stringIgnoreCase (pack "builtin") *> position) <*> rest
        ]
    record position' premarked position = Premark position Unordered position' premarked
    builtin position' premarked position = Premark position Builtin position' premarked
    fields position' premarked position = Premark position Fields position' premarked
    token = Premark <$> position <*> lexeme hashes <*> position <*> rest
    done = Predone <$> position <* eof

trailingLine :: Position -> Premarked -> Bool
trailingLine position1 premark
  | Premark position2 _ _ _ <- premark = go position2
  | Predone position2 <- premark = go position2
  where
    go position2 = line position2 > line position1

data Marked
  = Token !Position !Lexeme Marked
  | Open !Position !Int Marked
  | Line !Position !Int Marked
  | Done !Position !Bool
  deriving (Show)

mark :: Premarked -> Marked
mark premark@(Premark position token _ _)
  | OpenBrace <- token = go premark
  | Module <- token = go premark
  | otherwise = Open position indent $ go premark
  where
    indent = column position
    go :: Premarked -> Marked
    go = \case
      Premark position token position' premark ->
        Token position token $
          if
            | token `elem` [Let, Where, Do, Of] -> open position' premark
            | Backslash <- token,
              Premark position Case position' premark <- premark,
              let indent = column position ->
                if trailingLine position' premark
                  then Line position' indent $ Token position Case $ open position' premark
                  else Token position Case $ open position' premark
            | If <- token, Premark _ Bar _ _ <- premark -> open position' premark
            | If <- token, Premark _ RightArrow _ _ <- premark -> open position' premark
            | If <- token, Premark _ Of _ _ <- premark -> open position' premark
            | trailingLine position' premark,
              Premark position _ _ _ <- premark,
              let indent = column position ->
                Line position' indent (go premark)
            | otherwise -> go premark
        where
          open position' premark = case premark of
            Premark position token' _ _
              | token' /= OpenBrace ->
                  let indent = column position
                   in Open position' indent (go premark)
              | otherwise -> go premark
            Predone position -> Done position True
      Predone position -> Done position False
mark (Predone position) = Done position False

data Lexer
  = -- lexing haskell is nondeterministic due to `}` insertion
    -- second lexer should be looked at when a second `}` is expected
    -- but not found
    Lex !Position !Lexeme Lexer Lexer
  | End !Position
  | ErrorBrace !Position
  | ErrorParen !Position
  | ErrorBracket !Position
  | ErrorPragma !Position

instance Source Lexer where
  info = \case
    Lex position _ _ _ -> position
    End position -> position
    ErrorBrace position -> position
    ErrorParen position -> position
    ErrorBracket position -> position
    ErrorPragma position -> position
  found = \case
    Lex _ token _ _ -> fromString $ show (format token)
    End _ -> Strings.endOfFile
    ErrorBrace _ -> Strings.braceIdentionError
    ErrorParen _ -> Strings.parenIdentionError
    ErrorBracket _ -> Strings.bracketIdentionError
    ErrorPragma _ -> Strings.pragmaIdentionError

-- extend layout rules to support not insert braces inside of parens and brackets
-- this allows code like this
{-
f x = [
  1
]
-}
data Brace
  = Indent !Int
  | Brace
  | Paren
  | Bracket
  | Pragma
  deriving (Eq)

layout :: [Brace] -> Marked -> Lexer
layout (Indent m : ms) (Line position n ts)
  | m == n = Lex position Semicolon (layout (Indent m : ms) ts) (ErrorBrace position)
  | n < m = Lex position CloseBrace (layout ms (Line position n ts)) (ErrorBrace position)
layout ms (Line _ _ ts) = layout ms ts
layout ms (Open position n ts)
  | legal ms = Lex position OpenBrace (layout (Indent n : ms) ts) (ErrorBrace position)
  where
    -- indention can decrease when surrounded by explicit braces
    -- seems odd, but Haskell report seems to imply this is correct
    legal (Indent m : _) = n > m
    legal [] = True
    legal (Brace : _) = True
    legal (_ : ms) = legal ms
layout ms (Open position n ts) =
  Lex
    position
    OpenBrace
    (Lex position CloseBrace (layout ms (Line position n ts)) (ErrorBrace position))
    (ErrorBrace position)
layout ms ts@(Token position CloseBrace ts') = case ms of
  (Brace : ms) -> Lex position CloseBrace (layout ms ts') (ErrorBrace position)
  (Indent _ : ms) -> Lex position CloseBrace (layout ms ts) (ErrorBrace position)
  _ -> ErrorBrace position
layout ms ts@(Token position CloseParen ts') = case ms of
  (Paren : ms) -> Lex position CloseParen (layout ms ts') (ErrorBrace position)
  (Indent _ : ms) -> Lex position CloseBrace (layout ms ts) (ErrorBrace position)
  _ -> ErrorParen position
layout ms ts@(Token position CloseBracket ts') = case ms of
  (Bracket : ms) -> Lex position CloseBracket (layout ms ts') (ErrorBrace position)
  (Indent _ : ms) -> Lex position CloseBrace (layout ms ts) (ErrorBrace position)
  _ -> ErrorBracket position
layout ms ts@(Token position ClosePragma ts') = case ms of
  (Pragma : ms) -> Lex position ClosePragma (layout ms ts') (ErrorBrace position)
  (Indent _ : ms) -> Lex position CloseBrace (layout ms ts) (ErrorBrace position)
  _ -> ErrorPragma position
layout ms (Token position OpenBrace ts) = Lex position OpenBrace (layout (Brace : ms) ts) (ErrorBrace position)
layout ms (Token position OpenParen ts) = Lex position OpenParen (layout (Paren : ms) ts) $ case ms of
  (Indent _ : ms') -> layout ms' (Token position OpenParen ts)
  _ -> ErrorBrace position
layout ms (Token position OpenBracket ts) = Lex position OpenBracket (layout (Bracket : ms) ts) $ case ms of
  (Indent _ : ms') -> layout ms' (Token position OpenBracket ts)
  _ -> ErrorBrace position
layout ms (Token position token ts) | pragma = Lex position token (layout (Pragma : ms) ts) $ case ms of
  (Indent _ : ms') -> layout ms' (Token position token ts)
  _ -> ErrorBrace position
  where
    pragma = case token of
      Unordered -> True
      Builtin -> True
      Fields -> True
      _ -> False
layout ms ts@(Token position t ts') = Lex position t (layout ms ts') $ case ms of
  (Indent _ : ms') -> layout ms' ts
  _ -> ErrorBrace position
layout (Indent _ : ms) ts@(Done position False) = Lex position CloseBrace (layout ms ts) (ErrorBrace position)
layout (Brace : _) (Done position _) = ErrorBrace position
layout (Paren : _) (Done position _) = ErrorParen position
layout (Bracket : _) (Done position _) = ErrorBracket position
layout (Pragma : _) (Done position _) = ErrorPragma position
layout [] (Done position False) = End position
layout ms (Done position True) =
  Lex
    position
    OpenBrace
    (Lex position CloseBrace (layout ms (Done position False)) (ErrorBrace position))
    (ErrorBrace position)

lexer :: Extensions -> Parser Stream (Lexer, Extensions)
lexer baseline = do
  toggles <- header
  let extended = foldl extend baseline toggles
  premark <- premarked (magicHash extended)
  let arrows = if regions extended then regionArrows else id
      strict = if bangPatterns extended then bangs else id
      structs = if structDeclarations extended then structKeywords else id
      linear = if linearTypes extended then linearArrows else id
      inlines = if inlineFunctions extended then inlineKeywords else id
      marked = mark (strict (inlines (structs (linear (arrows premark)))))
      rendered = layout [] marked
  pure (rendered, extended)

-- |
-- Where the @InlineFunctions@ extension is on, an @inline@ written before a
-- variable's name is the keyword that declares inline functions, as in
-- @inline square, cube@. Anything else written @inline@ is a name.
inlineKeywords :: Premarked -> Premarked
inlineKeywords = \case
  Premark start lexeme end rest@(Premark _ (Local :-. _) _ _)
    | lexeme == inline -> Premark start Inline end (inlineKeywords rest)
  Premark start lexeme end rest -> Premark start lexeme end (inlineKeywords rest)
  Predone position -> Predone position
  where
    inline = Local :-. VariableIdentifier' (pack "inline")

-- |
-- Where the @LinearTypes@ extension is on, a @%@ written straight before a
-- @1@, with an arrow after them, is the arrow of a linear function, as in
-- GHC: @a %1 -> b@, and so is a @⊸@. A @%@ written straight before a name,
-- or before brackets, with an arrow after that, is the @%@ of a
-- multiplicity written on the arrow: @a %m -> b@, @a %Many -> b@ or
-- @a %(MultMul m n) -> b@. Anything else is the operators and numbers it is
-- written as.
linearArrows :: Premarked -> Premarked
linearArrows = \case
  Premark start lexeme end (Premark start' (Integer 1) _ (Premark _ RightArrow end' rest))
    | lexeme == percent,
      line end == line start',
      column end == column start' ->
        Premark start LinearArrow end' (linearArrows rest)
  Premark start lexeme end rest@(Premark start' _ _ _)
    | lexeme == percent,
      line end == line start',
      column end == column start',
      Just (Premark _ RightArrow _ _) <- multiplicity rest ->
        Premark start Multiplying end (linearArrows rest)
  Premark start lexeme end rest
    | lexeme == lollipop -> Premark start LinearArrow end (linearArrows rest)
  Premark start lexeme end rest -> Premark start lexeme end (linearArrows rest)
  Predone position -> Predone position
  where
    percent = Local :-: VariableSymbol' (pack "%")
    lollipop = Local :-: VariableSymbol' (pack "\x22B8")
    -- What follows the multiplicity, if what is next is a name or brackets.
    multiplicity = \case
      Premark _ (_ :-. _) _ rest -> Just rest
      Premark _ (_ :=. _) _ rest -> Just rest
      Premark _ OpenParen _ rest -> closing (0 :: Int) rest
      _ -> Nothing
    closing depth = \case
      Premark _ CloseParen _ rest
        | depth == 0 -> Just rest
        | otherwise -> closing (depth - 1) rest
      Premark _ OpenParen _ rest -> closing (depth + 1) rest
      Premark _ _ _ rest -> closing depth rest
      Predone _ -> Nothing

-- |
-- Where the @StructDeclarations@ extension is on, a @struct@ written before
-- the name of a type, a constructor's name, is the keyword that starts the
-- declaration of a struct, and a @struct#@ there, which is one name only
-- where the @MagicHash@ extension is on, starts that of an unboxed struct.
-- Anything else written @struct@ is a name, as it is everywhere where the
-- extension is off, so @struct x = x@ still defines a function.
structKeywords :: Premarked -> Premarked
structKeywords = \case
  Premark start lexeme end rest@(Premark _ (Local :=. _) _ _)
    | lexeme == struct -> Premark start Struct end (structKeywords rest)
    | lexeme == unboxed -> Premark start UnboxedStruct end (structKeywords rest)
  Premark start lexeme end rest -> Premark start lexeme end (structKeywords rest)
  Predone position -> Predone position
  where
    struct = Local :-. VariableIdentifier' (pack "struct")
    unboxed = Local :-. VariableIdentifier' (pack "struct#")

-- |
-- The brackets of ST arrows, @a -[s]> b@, where the @Regions@ extension is
-- on: a @-@ written straight before a @[@ opens one if the @]@ that closes
-- that @[@ has a @>@ written straight after it, and that @]@ and @>@ close
-- it. Anything else is the operators and brackets it is written as, so
-- @x -[1] !! 0@ is still an expression.
regionArrows :: Premarked -> Premarked
regionArrows premarked = rebuild (go tokens)
  where
    (tokens, done) = flatten premarked
    flatten = \case
      Predone position -> ([], position)
      Premark start lexeme end rest ->
        let (rest', position) = flatten rest
         in ((start, lexeme, end) : rest', position)
    rebuild = foldr (\(start, lexeme, end) rest -> Premark start lexeme end rest) (Predone done)
    go = \case
      (start, lexeme, end) : (start', OpenBracket, end') : rest
        | lexeme == minus,
          same end start',
          Just (inside, close, after) <- closing (0 :: Int) [] rest ->
            (start, OpenRegionArrow, end') : go inside ++ close : go after
      token : rest -> token : go rest
      [] -> []
    -- The @]@ that closes the bracket that is open, if a @>@ is written
    -- straight after it: what comes before it, the two as one, and what
    -- comes after them.
    closing depth before = \case
      (start, CloseBracket, end) : (start', greater, end') : rest
        | depth == 0,
          greater == greaterThan,
          same end start' ->
            Just (reverse before, (start, CloseRegionArrow, end'), rest)
      token@(_, CloseBracket, _) : rest
        | depth == 0 -> Nothing
        | otherwise -> closing (depth - 1) (token : before) rest
      token@(_, OpenBracket, _) : rest -> closing (depth + 1) (token : before) rest
      token : rest -> closing depth (token : before) rest
      [] -> Nothing
    minus = Local :-: VariableSymbol' (pack "-")
    greaterThan = Local :-: VariableSymbol' (pack ">")
    same one other = line one == line other && column one == column other
