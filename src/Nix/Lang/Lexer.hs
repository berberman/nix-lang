-- | The rules of Nix syntax that the parser and the printers share:
-- character classes, operators and precedence, where parentheses are
-- needed, and how literals, strings and names are spelled.
module Nix.Lang.Lexer
  ( -- * Character classes
    isNixSpace,
    isLineCommentEnd,
    isAsciiLetter,
    isIdentStart,
    isIdentChar,
    isPathChar,
    isSchemeChar,
    isUriChar,
    reservedNames,
    isPlainIdentifier,

    -- * Operators and precedence
    binaryOpText,
    Assoc (..),
    opAssoc,
    Prec (..),
    exprPrec,
    isOrApp,
    Position (..),
    needsParens,

    -- * Literals
    readFloat,
    literalSpelling,

    -- * Strings and names
    StringContext (..),
    stringDelimiter,
    Next (..),
    followers,
    decodeStringLiteral,
    encodeStringLiteral,
    stringSpelling,
    attrNameSpelling,

    -- * Trivia
    lexTrivia,
  )
where

import Control.Applicative ((<|>))
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Nix.Lang.Annotation
import Nix.Lang.Types (BinaryOp (..), NixExpr (..), NixLiteral (..), NixStringKind (..), NixStringPart (..))
import Text.Read (readMaybe)

--------------------------------------------------------------------------------
-- Character classes

-- | Whitespace as understood by Nix.
isNixSpace :: Char -> Bool
isNixSpace c = c == ' ' || c == '\t' || c == '\r' || c == '\n'

-- | The characters that end a line comment, as in Nix.
isLineCommentEnd :: Char -> Bool
isLineCommentEnd c = c == '\n' || c == '\r'

-- | Identifiers, paths and URIs are made of ASCII characters only.
isAsciiLetter :: Char -> Bool
isAsciiLetter c = isAsciiUpper c || isAsciiLower c

isIdentStart :: Char -> Bool
isIdentStart c = isAsciiLetter c || c == '_'

isIdentChar :: Char -> Bool
isIdentChar c = isAsciiLetter c || isDigit c || c == '_' || c == '\'' || c == '-'

-- | The characters of a path between slashes. A path can also start with
-- @~@, as in @~/foo@.
isPathChar :: Char -> Bool
isPathChar c = isAsciiLetter c || isDigit c || c `elem` ("._-+" :: String)

-- | The characters of the scheme of a URI, after its first letter.
isSchemeChar :: Char -> Bool
isSchemeChar c = isAsciiLetter c || isDigit c || c `elem` ("+-." :: String)

isUriChar :: Char -> Bool
isUriChar c = isAsciiLetter c || isDigit c || c `elem` ("~!@$%&*-=_+:,./?'" :: String)

-- | Keywords that cannot be used as identifiers.
reservedNames :: [Text]
reservedNames = ["rec", "let", "in", "with", "inherit", "assert", "if", "then", "else"]

-- | Whether a name can be written as a bare identifier (as opposed to a
-- quoted attribute name).
isPlainIdentifier :: Text -> Bool
isPlainIdentifier t = case T.uncons t of
  Just (c, rest) -> isIdentStart c && T.all isIdentChar rest && t `notElem` reservedNames
  Nothing -> False

--------------------------------------------------------------------------------
-- Operators

binaryOpText :: BinaryOp -> Text
binaryOpText = \case
  OpConcat -> "++"
  OpMul -> "*"
  OpDiv -> "/"
  OpAdd -> "+"
  OpSub -> "-"
  OpUpdate -> "//"
  OpLT -> "<"
  OpLE -> "<="
  OpGT -> ">"
  OpGE -> ">="
  OpEq -> "=="
  OpNEq -> "!="
  OpAnd -> "&&"
  OpOr -> "||"
  OpImpl -> "->"
  OpPipeInto -> "|>"
  OpPipeFrom -> "<|"

-- | Operator associativity.
data Assoc = AssocLeft | AssocRight | AssocNone
  deriving (Eq)

-- | Precedence levels, from loosest to tightest binding. An operator binds
-- as tightly as its precedence ('opPrec'), and so does an expression made
-- with it ('exprPrec').
data Prec
  = PrecLowest
  | PrecPipeFrom
  | PrecPipeInto
  | PrecImpl
  | PrecOr
  | PrecAnd
  | PrecEq
  | PrecCmp
  | PrecUpdate
  | PrecNot
  | PrecAdd
  | PrecMul
  | PrecConcat
  | PrecHasAttr
  | PrecNeg
  | PrecApp
  | PrecSelect
  | PrecAtom
  deriving (Eq, Ord)

opPrec :: BinaryOp -> Prec
opPrec = \case
  OpConcat -> PrecConcat
  OpMul -> PrecMul
  OpDiv -> PrecMul
  OpAdd -> PrecAdd
  OpSub -> PrecAdd
  OpUpdate -> PrecUpdate
  OpLT -> PrecCmp
  OpLE -> PrecCmp
  OpGT -> PrecCmp
  OpGE -> PrecCmp
  OpEq -> PrecEq
  OpNEq -> PrecEq
  OpAnd -> PrecAnd
  OpOr -> PrecOr
  OpImpl -> PrecImpl
  OpPipeInto -> PrecPipeInto
  OpPipeFrom -> PrecPipeFrom

opAssoc :: BinaryOp -> Assoc
opAssoc = \case
  OpConcat -> AssocRight
  OpUpdate -> AssocRight
  OpImpl -> AssocRight
  OpPipeFrom -> AssocRight
  OpEq -> AssocNone
  OpNEq -> AssocNone
  OpLT -> AssocNone
  OpLE -> AssocNone
  OpGT -> AssocNone
  OpGE -> AssocNone
  _ -> AssocLeft

-- | How tightly an expression binds, by the grammar.
exprPrec :: NixExpr p -> Prec
exprPrec = \case
  NixLit _ (NixInteger n) | n < 0 -> PrecNeg
  NixLit _ (NixFloat d) | d < 0 || isNegativeZero d -> PrecNeg
  NixSelect {} -> PrecSelect
  e | isOrApp e -> PrecSelect
  NixApp {} -> PrecApp
  NixNegApp {} -> PrecNeg
  NixHasAttr {} -> PrecHasAttr
  NixBinApp _ op _ _ -> opPrec op
  NixNotApp {} -> PrecNot
  NixLam {} -> PrecLowest
  NixLet {} -> PrecLowest
  NixIf {} -> PrecLowest
  NixWith {} -> PrecLowest
  NixAssert {} -> PrecLowest
  _ -> PrecAtom

-- | Whether an expression is a function applied to the variable @or@, as in
-- @f or@. Nix allows @or@ as a variable only there, after a term without a
-- selection, and @f or@ binds as tightly as a selection: @g f or@ is
-- @g (f or)@.
isOrApp :: NixExpr p -> Bool
isOrApp = \case
  NixApp _ _ (NixVar _ "or") -> True
  _ -> False

-- | Where an expression appears, as far as parentheses are concerned.
data Position
  = -- | Where any expression may appear, such as the body of a lambda.
    Anywhere
  | -- | A list element, an argument, or the default of a selection.
    Term
  | -- | The function of an application.
    Function
  | -- | The function applied to @or@, as in @f or@.
    OrFunction
  | -- | The expression a selection is made from.
    Selected
  | -- | The left operand of a binary operator.
    LeftOf BinaryOp
  | -- | The right operand of a binary operator.
    RightOf BinaryOp
  | -- | The operand of @!@.
    NotOperand
  | -- | The operand of unary @-@.
    NegOperand
  | -- | The expression an attribute is tested on.
    HasAttrOperand

-- | Whether an expression that binds as tightly as the given precedence
-- needs parentheses in a position.
needsParens :: Position -> Prec -> Bool
needsParens pos prec = case pos of
  Anywhere -> False
  Term -> prec < PrecSelect
  Function -> prec < PrecApp
  OrFunction -> prec < PrecAtom
  Selected -> prec < PrecAtom
  LeftOf op -> operandOf op AssocLeft
  RightOf op -> operandOf op AssocRight
  NotOperand -> prec < PrecNot
  NegOperand -> prec < PrecNeg
  HasAttrOperand -> prec <= PrecHasAttr
  where
    -- The two pipes cannot be mixed without parentheses, so an operand of one
    -- is the same pipe or binds at least as tightly as @->@.
    operandOf op side
      | prec == opPrec op = opAssoc op /= side
      | otherwise = prec < max PrecImpl (opPrec op)

--------------------------------------------------------------------------------
-- Literals

-- | The canonical spelling of a literal.
renderLiteral :: NixLiteral -> Text
renderLiteral = \case
  NixInteger n -> T.pack (show n)
  NixFloat d -> T.pack (show d)
  NixBoolean True -> "true"
  NixBoolean False -> "false"
  NixNull -> "null"
  NixUri uri -> uri

-- | Read the source spelling of a literal of the same kind as the given one.
readLiteral :: NixLiteral -> Text -> Maybe NixLiteral
readLiteral like src = case like of
  NixInteger _ | T.all isDigit src -> NixInteger <$> readMaybe (T.unpack src)
  NixFloat _ -> NixFloat <$> readFloat src
  NixBoolean _ | src == "true" -> Just (NixBoolean True)
  NixBoolean _ | src == "false" -> Just (NixBoolean False)
  NixNull | src == "null" -> Just NixNull
  NixUri _ -> Just (NixUri src)
  _ -> Nothing

-- | Read a float as Nix writes it: digits with a dot somewhere, and an
-- optional exponent, as in @1.5@, @.5@, @1.@ or @1.5e3@.
readFloat :: Text -> Maybe Double
readFloat src
  | (mantissa, expo) <- T.break (`elem` ("eE" :: String)) src,
    (whole, frac) <- T.break (== '.') mantissa,
    Just (_, fracDigits) <- T.uncons frac,
    T.all isDigit whole,
    T.all isDigit fracDigits,
    not (T.null whole && T.null fracDigits),
    validExponent expo =
      readMaybe (T.unpack (orZero whole <> "." <> orZero fracDigits <> expo))
  | otherwise = Nothing
  where
    orZero t = if T.null t then "0" else t
    validExponent e = case T.uncons e of
      Nothing -> True
      Just (_, rest) -> let digits = fromMaybe rest (T.stripPrefix "-" rest <|> T.stripPrefix "+" rest) in not (T.null digits) && T.all isDigit digits

-- | How to spell a literal given its source spelling: as in the source,
-- unless the value was changed.
literalSpelling :: Text -> NixLiteral -> Text
literalSpelling src l
  | readLiteral l src == Just l = src
  | otherwise = renderLiteral l

--------------------------------------------------------------------------------
-- Strings

-- | Where a run of literal string text appears.
data StringContext
  = InDoubleQuoted
  | InIndented
  | InPath
  deriving (Show, Eq)

-- | The quotes of a kind of string, and where its text appears.
stringDelimiter :: NixStringKind -> (Text, StringContext)
stringDelimiter = \case
  NixDoubleQuoted -> ("\"", InDoubleQuoted)
  NixIndented -> ("''", InIndented)

-- | Decode the source spelling of a run of literal text. As in Nix, a line
-- of a double-quoted string can end with LF, CR LF or CR, and is read as
-- ending with LF, while an indented string keeps its line endings.
decodeStringLiteral :: StringContext -> Text -> Text
decodeStringLiteral = \case
  InDoubleQuoted -> T.pack . goDouble . T.unpack
  InIndented -> T.pack . goIndented . T.unpack
  InPath -> id
  where
    goDouble = \case
      '\\' : c : rest -> unescape c : goDouble rest
      '\r' : '\n' : rest -> '\n' : goDouble rest
      '\r' : rest -> '\n' : goDouble rest
      c : rest -> c : goDouble rest
      [] -> []
    goIndented = \case
      '\'' : '\'' : '$' : rest -> '$' : goIndented rest
      '\'' : '\'' : '\'' : rest -> '\'' : '\'' : goIndented rest
      '\'' : '\'' : '\\' : c : rest -> unescape c : goIndented rest
      c : rest -> c : goIndented rest
      [] -> []
    unescape = \case
      'n' -> '\n'
      'r' -> '\r'
      't' -> '\t'
      c -> c

-- | What follows a run of literal text in a string, which decides how its
-- end must be spelled: a @$@ at the end runs into an interpolation or into
-- more text, and so does a @'@ at the end of the text of an indented string.
-- A carriage return can run into a line feed at the start of more text.
data Next
  = -- | The closing quotes.
    NextEnd
  | NextInterpol
  | -- | More literal text, as in a tree that was built or edited.
    NextLiteral
  deriving (Show, Eq)

-- | What follows each part of a string or a path.
followers :: [NixStringPart p] -> [Next]
followers parts = fmap next (drop 1 parts) <> [NextEnd]
  where
    next = \case
      NixStringInterpol {} -> NextInterpol
      NixStringLiteral {} -> NextLiteral

-- | Spell out literal text so that it reads back as the same text, given
-- what follows it.
encodeStringLiteral :: StringContext -> Next -> Text -> Text
encodeStringLiteral ctx next t = case ctx of
  InPath -> t
  InDoubleQuoted -> T.pack (goDouble (T.unpack t))
  InIndented -> T.pack (concat (separateQuotes (indentedChunks (T.unpack t))))
  where
    goDouble = \case
      '$' : '{' : rest -> '\\' : '$' : '{' : goDouble rest
      "$" | next /= NextEnd -> "\\$"
      '\\' : rest -> '\\' : '\\' : goDouble rest
      '"' : rest -> '\\' : '"' : goDouble rest
      '\n' : rest -> '\\' : 'n' : goDouble rest
      '\r' : rest -> '\\' : 'r' : goDouble rest
      '\t' : rest -> '\\' : 't' : goDouble rest
      c : rest -> c : goDouble rest
      [] -> []
    indentedChunks = \case
      '$' : '{' : rest -> "''$" : "{" : indentedChunks rest
      "$" | next /= NextEnd -> ["''$"]
      '\'' : '\'' : rest -> "'''" : indentedChunks rest
      c : rest -> [c] : indentedChunks rest
      [] -> []
    -- A lone quote must not run into a following quote, be it the start of
    -- an escape sequence or the closing delimiter.
    separateQuotes = \case
      "'" : quote@('\'' : _) : rest -> "''\\'" : separateQuotes (quote : rest)
      ["'"] | next /= NextInterpol -> ["''\\'"]
      c : rest -> c : separateQuotes rest
      [] -> []

-- | How to spell literal string text given its source spelling: as in the
-- source, unless the text was changed or what follows it was (see 'Next').
stringSpelling :: StringContext -> Next -> Text -> Text -> Text
stringSpelling ctx next src txt
  | decodeStringLiteral ctx src == txt && not runsOn = src
  | otherwise = encodeStringLiteral ctx next txt
  where
    runsOn = case ctx of
      InDoubleQuoted -> (next /= NextEnd && endsWithDollar src) || (next == NextLiteral && "\r" `T.isSuffixOf` src)
      InIndented -> (next /= NextEnd && endsWithDollar src) || (next /= NextInterpol && endsWithQuote src)
      InPath -> False
    -- Whether the spelling ends with a @$@ or a @'@ that is not escaped or
    -- paired with the character before it.
    endsWithDollar = go . T.unpack
      where
        go = case ctx of
          InDoubleQuoted -> \case
            "$" -> True
            '\\' : _ : rest -> go rest
            '$' : c : rest | c `notElem` ("{\"\\" :: String) -> go rest
            _ : rest -> go rest
            [] -> False
          _ -> \case
            "$" -> True
            '\'' : '\'' : '\\' : _ : rest -> go rest
            '\'' : '\'' : _ : rest -> go rest
            '$' : c : rest | c `notElem` ("{'" :: String) -> go rest
            _ : rest -> go rest
            [] -> False
    endsWithQuote = go . T.unpack
      where
        go = \case
          "'" -> True
          '\'' : '\'' : '\\' : _ : rest -> go rest
          '\'' : '\'' : _ : rest -> go rest
          _ : rest -> go rest
          [] -> False

-- | How to write an attribute name: as it is if it is an identifier, and
-- quoted otherwise, as with @"Cargo.lock"@ or @"if"@.
attrNameSpelling :: Text -> Text
attrNameSpelling name
  | isPlainIdentifier name = name
  | otherwise = "\"" <> encodeStringLiteral InDoubleQuoted NextEnd name <> "\""

--------------------------------------------------------------------------------
-- Trivia

-- | Split the text between two tokens into trivia, with indentation given as
-- absolute column counts. The flag tells whether the text runs to the end of
-- the input (so that its last line holds no token).
lexTrivia :: Bool -> Text -> Either Text Trivia
lexTrivia atEof = go
  where
    go t = case T.uncons t of
      Nothing -> Right []
      Just ('\n', rest) -> (Newline :) <$> lineStart rest
      Just (c, _)
        | isHorizontalSpace c ->
            let (ws, rest) = T.span isHorizontalSpace t
             in (Whitespace ws :) <$> go rest
      Just ('#', rest) ->
        let (comment, rest') = T.break isLineCommentEnd rest
         in (LineComment comment :) <$> go rest'
      _
        | Just body <- T.stripPrefix "/*" t ->
            case T.breakOn "*/" body of
              (comment, rest)
                | not (T.null rest) -> (BlockComment comment :) <$> go (T.drop 2 rest)
              _ -> Left "unterminated block comment"
        | otherwise -> Left ("unexpected text between tokens: " <> T.take 20 t)

    -- After a line feed: the indentation of a non-blank line becomes an
    -- 'Indent', while a blank line's whitespace is kept verbatim.
    lineStart t =
      let (spaces, rest) = T.span (== ' ') t
       in if isBlank rest
            then ([Whitespace spaces | not (T.null spaces)] <>) <$> go rest
            else (Indent (T.length spaces) :) <$> go rest

    isBlank t = case T.uncons (T.dropWhile isHorizontalSpace t) of
      Just ('\n', _) -> True
      Nothing -> atEof
      _ -> False

    isHorizontalSpace c = isNixSpace c && c /= '\n'
