-- | Parsing Nix source into annotated trees.
--
-- The resulting trees remember every token and all whitespace and comments,
-- so that 'Nix.Lang.ExactPrint.exactPrint' gives back the source unchanged:
--
-- > import Nix.Lang.ExactPrint (exactPrint)
-- > import Nix.Lang.Parser (parseFile)
-- >
-- > roundTrip :: Text -> Bool
-- > roundTrip src = fmap exactPrint (parseFile "<input>" src) == Right src
module Nix.Lang.Parser
  ( ParseError,
    parseErrorMessage,
    parseFile,
    parseExpr,
    parseBinding,
  )
where

import Control.Exception (Exception (..))
import Control.Monad (guard, void, when)
import Control.Monad.Combinators.Expr
import Data.Bifunctor (first)
import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Nix.Lang.Annotation
import Nix.Lang.ExactPrint (ExactPrint, attachTrivia)
import Nix.Lang.Lexer
import Nix.Lang.Types
import Nix.Lang.Types.Ps
import Text.Megaparsec hiding (ParseError, Token)
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

--------------------------------------------------------------------------------
-- Entry points

-- | A syntax error.
newtype ParseError = ParseError (ParseErrorBundle Text Void)
  deriving (Eq)

instance Show ParseError where
  show = parseErrorMessage

instance Exception ParseError

-- | A human-readable description of the error, with its location.
parseErrorMessage :: ParseError -> String
parseErrorMessage (ParseError bundle) = errorBundlePretty bundle

-- | Parse a Nix file. The file path is only used in error messages.
parseFile :: FilePath -> Text -> Either ParseError File
parseFile file src = runP file src $ File <$> (skipTrivia *> expr <* eof) <*> pure []

-- | Parse an expression. Whitespace and comments after it are dropped.
parseExpr :: Text -> Either ParseError Expr
parseExpr src = runP "<expr>" src (skipTrivia *> expr <* eof)

-- | Parse a binding, such as @a.b = 1;@ or @inherit (pkgs) hello;@.
-- Whitespace and comments after it are dropped.
parseBinding :: Text -> Either ParseError Binding
parseBinding src = runP "<binding>" src (skipTrivia *> binding <* eof)

runP :: (ExactPrint a) => FilePath -> Text -> Parser a -> Either ParseError a
runP file src p = do
  x <- first ParseError (runParser p file src)
  -- Tokens cover everything but trivia, so this cannot fail unless the
  -- parser is wrong.
  either (\err -> error ("Nix.Lang.Parser: internal error: " <> T.unpack err)) Right (attachTrivia src x)

--------------------------------------------------------------------------------
-- Tokens
--
-- The parser records where tokens are; the trivia between them is filled in
-- afterwards by 'attachTrivia'.

type Parser = Parsec Void Text

skipTrivia :: Parser ()
skipTrivia = L.space (void (takeWhile1P (Just "white space") isNixSpace)) lineComment (L.skipBlockComment "/*" "*/")
  where
    lineComment = char '#' *> void (takeWhileP Nothing (not . isLineCommentEnd))

-- | A token, without the trivia after it.
rawToken :: Parser a -> Parser (a, Tok)
rawToken p = do
  start <- getOffset
  x <- p
  end <- getOffset
  pure (x, Tok [] (Just (SrcSpan (offsetLoc start) (offsetLoc end))))
  where
    offsetLoc o = SrcLoc o 0 0

-- | A token, followed by trivia.
lexeme :: Parser a -> Parser (a, Tok)
lexeme p = rawToken p <* skipTrivia

symbol :: Text -> Parser Tok
symbol s = snd <$> lexeme (string s)

-- | A keyword: not the start of a longer identifier, as in @letters@, of a
-- path, as in @let/foo@, or of a URI, as in @if:x@.
keyword :: Text -> Parser Tok
keyword k = try (snd <$> lexeme (string k <* notFollowedBy (satisfy isIdentChar) <* notPath <* notFollowedBy uriContinues))
  where
    uriContinues = takeWhileP Nothing isSchemeChar *> char ':' *> satisfy isUriChar

-- | An identifier that is not a keyword, such as an attribute name.
identifier :: Parser (Text, Tok)
identifier = try . lexeme $ do
  notPath
  x <- T.cons <$> satisfy isIdentStart <*> takeWhileP Nothing isIdentChar <?> "identifier"
  when (x `elem` reservedNames) $
    fail ("'" <> T.unpack x <> "' is a reserved name")
  pure x

-- | The name of a variable or an argument. Unlike an attribute name, this
-- cannot be @or@ (but see 'term').
name :: Parser (Text, Tok)
name = try $ do
  (x, t) <- identifier
  when (x == "or") $
    fail "'or' is a keyword"
  pure (x, t)

-- | Whether text starts with a path (other than one that starts with @~@).
startsWithPath :: Text -> Bool
startsWithPath = startsWithPathSlash . T.dropWhile isPathChar

-- | Whether text starts with the first slash of a path. More of the path has
-- to follow it: there is no path in @1/*c*/@, @a/ b@ or @a//b@.
startsWithPathSlash :: Text -> Bool
startsWithPathSlash t = case T.stripPrefix "/" t of
  Just rest -> maybe False (isPathChar . fst) (T.uncons rest) || "${" `T.isPrefixOf` rest
  Nothing -> False

-- | Nix always reads the longest token, and a path can start like many other
-- tokens: @a -b/c@ is @a@ applied to the path @-b/c@, and @a ? b/c@ is an
-- error.
notPath :: Parser ()
notPath = do
  input <- getInput
  when (startsWithPath input) $
    fail "unexpected path"

dot :: Parser Tok
dot = try (snd <$> lexeme (notPath *> char '.' <* notFollowedBy (char '.')))

--------------------------------------------------------------------------------
-- Literals

integer :: Parser Expr
integer = do
  ((src, n), t) <- lexeme (match L.decimal)
  pure (NixLit (AnnLit t src) (NixInteger n))

-- | A float as Nix reads it: @1.5@, @1.@, @.5@ or @0.5@, with an optional
-- exponent, as in @1.5e3@. There must be a dot: @1e3@ is @1@ followed by
-- @e3@.
float :: Parser Expr
float = do
  (src, t) <- lexeme (try (fst <$> match nixFloat))
  case readFloat src of
    Just d -> pure (NixLit (AnnLit t src) (NixFloat d))
    Nothing -> fail "invalid float"
  where
    nixFloat = mantissa *> optional (try expo)
    mantissa =
      try (satisfy (\c -> isDigit c && c /= '0') *> takeWhileP Nothing isDigit *> char '.' *> takeWhileP Nothing isDigit)
        <|> (optional (char '0') *> char '.' *> takeWhile1P Nothing isDigit)
    expo = satisfy (`elem` ("eE" :: String)) *> optional (satisfy (`elem` ("+-" :: String))) *> takeWhile1P Nothing isDigit

keywordLiteral :: Text -> NixLiteral -> Parser Expr
keywordLiteral k lit = (\t -> NixLit (AnnLit t k) lit) <$> keyword k

uri :: Parser Expr
uri = do
  (src, t) <- lexeme (fst <$> match uriText)
  pure (NixLit (AnnLit t src) (NixUri src))
  where
    uriText = do
      void (satisfy isAsciiLetter)
      void (takeWhileP (Just "scheme") isSchemeChar)
      void (char ':')
      void (takeWhile1P (Just "uri") isUriChar)

--------------------------------------------------------------------------------
-- Strings and paths

-- | @${ e }@ in a string or a path.
interpolation :: Parser StringPart
interpolation = do
  open <- symbol "${"
  e <- expr
  (_, close) <- rawToken (char '}')
  pure (NixStringInterpol (AnnInterpol open close) e)

-- | A run of literal text.
literalRun :: StringContext -> Parser a -> Parser StringPart
literalRun ctx p = do
  ((src, _), t) <- rawToken (match p)
  pure (NixStringLiteral (AnnStringLiteral t src) (decodeStringLiteral ctx src))

-- | A @$@ that does not start an interpolation.
dollar :: Parser Text
dollar = string "$$" <|> try (T.singleton <$> char '$' <* notFollowedBy (char '{'))

-- | A double-quoted string, as an expression or as an attribute name.
doubleQuoted :: Parser (AnnString, [StringPart])
doubleQuoted = do
  (_, open) <- rawToken (char '"')
  parts <- many (literalRun InDoubleQuoted (some piece) <|> interpolation)
  close <- symbol "\""
  pure (AnnString open close, parts)
  where
    piece =
      dollar
        <|> (T.cons <$> char '\\' <*> (T.singleton <$> anySingle))
        <|> takeWhile1P Nothing (\c -> c /= '"' && c /= '$' && c /= '\\')

indented :: Parser (AnnString, [StringPart])
indented = do
  (_, open) <- rawToken (string "''")
  parts <- many (literalRun InIndented (some piece) <|> interpolation)
  close <- symbol "''"
  pure (AnnString open close, parts)
  where
    piece =
      dollar
        <|> try escape
        <|> takeWhile1P Nothing (\c -> c /= '\'' && c /= '$')
        <|> try (T.singleton <$> char '\'' <* notFollowedBy (char '\''))
    escape = do
      q <- string "''"
      (q <>) <$> (string "'" <|> string "$" <|> (T.cons <$> char '\\' <*> (T.singleton <$> anySingle)))

stringExpr :: Parser Expr
stringExpr = stringOf NixDoubleQuoted doubleQuoted <|> stringOf NixIndented indented
  where
    stringOf kind p = (\(a, parts) -> NixString a kind parts) <$> p

-- | A path, such as @./foo@, @a/${x}.nix@ or @~/foo@.
--
-- Once a path has started, Nix takes every path character, slash and
-- interpolation after it as part of the path, and only then rejects some of
-- them. A path cannot end with a slash. Before the first interpolation, one
-- slash too many is allowed, as in @a//b/${x}@, and without an interpolation
-- none is. After it, there can be any number of them.
path :: Parser Expr
path = do
  input <- getInput
  guard (maybe (startsWithPath input) startsWithPathSlash (T.stripPrefix "~" input))
  start <- literalRun InPath (optional (char '~') *> text)
  rest <- many (interpolation <|> literalRun InPath text)
  when (extraSlashes start > (if null rest then 0 else 1)) $
    fail "too many slashes in a path"
  when (endsWithSlash (last (start : rest))) $
    fail "a path cannot end with a slash"
  NixPath AnnPath (start : rest) <$ skipTrivia
  where
    text = takeWhile1P (Just "path") (\c -> isPathChar c || c == '/')
    extraSlashes = \case
      NixStringLiteral _ s -> length (filter (== ('/', '/')) (T.zip s (T.drop 1 s)))
      NixStringInterpol {} -> 0
    endsWithSlash = \case
      NixStringLiteral _ s -> T.isSuffixOf "/" s
      NixStringInterpol {} -> False

-- | A search path, such as @<nixpkgs/lib>@.
envPath :: Parser Expr
envPath = do
  (p, t) <- lexeme (char '<' *> (fst <$> match (sepBy1 (takeWhile1P Nothing isPathChar) (char '/'))) <* char '>')
  pure (NixEnvPath (AnnEnvPath t) p)

--------------------------------------------------------------------------------
-- Attributes and bindings

attrKey :: Parser AttrKey
attrKey = quoted <|> interpolated <|> static
  where
    quoted = uncurry NixDynamicStringAttrKey <$> doubleQuoted
    interpolated = do
      open <- symbol "${"
      e <- expr
      close <- symbol "}"
      pure (NixDynamicInterpolAttrKey (AnnInterpol open close) e)
    static = (\(x, t) -> NixStaticAttrKey (AnnStaticKey t) x) <$> identifier

attrPath :: Parser AttrPath
attrPath = do
  k <- attrKey
  (dots, ks) <- unzip <$> many ((,) <$> dot <*> attrKey)
  pure (NixAttrPath (AnnAttrPath dots) (k :| ks))

binding :: Parser Binding
binding = inherit <|> normal
  where
    inherit = do
      kw <- keyword "inherit"
      scope <- optional ((\o e c -> ((o, c), e)) <$> symbol "(" <*> expr <*> symbol ")")
      keys <- many attrKey
      semi <- symbol ";"
      pure (NixInheritBinding (AnnInherit kw (fst <$> scope) semi) (snd <$> scope) keys)
    normal = do
      p <- attrPath
      eq <- symbol "="
      e <- expr
      semi <- symbol ";"
      pure (NixNormalBinding (AnnBinding eq semi) p e)

--------------------------------------------------------------------------------
-- Functions

funcPat :: Parser FuncPat
funcPat = try setPat <|> varPat
  where
    varPat = (\(x, t) -> NixVarPat (AnnVarPat t) x) <$> nameBeforeColon
    -- @x:y@ is a URI, not a function.
    nameBeforeColon = notFollowedBy uri *> name
    setPat = try ((\a mk -> mk (Just a)) <$> asName <*> body) <|> (body <*> optional atName)
    asName = (\(x, t) at -> NixSetPatAs (AnnSetPatAs t at) NixSetPatAsLeading x) <$> name <*> symbol "@"
    atName = (\at (x, t) -> NixSetPatAs (AnnSetPatAs t at) NixSetPatAsTrailing x) <$> symbol "@" <*> nameBeforeColon
    body = do
      open <- symbol "{"
      (formals, ellipsis) <- formalsP
      close <- symbol "}"
      let ellipses = maybe NixSetPatNoEllipsis (const NixSetPatEllipsis) ellipsis
      pure $ \asPat -> NixSetPat (AnnSetPat open close ellipsis) ellipses asPat formals
    formalsP = ((\e -> ([], Just e)) <$> symbol "...") <|> option ([], Nothing) formal
    formal = do
      (x, t) <- name
      def <- optional ((,) <$> symbol "?" <*> expr)
      comma <- optional (symbol ",")
      let b c = NixFormal (AnnFormal t (fst <$> def) c) x (snd <$> def)
      case comma of
        Nothing -> pure ([b Nothing], Nothing)
        Just c -> first (b (Just c) :) <$> formalsP

lambda :: Parser Expr
lambda = do
  (pat, colon) <- try ((,) <$> funcPat <*> symbol ":")
  NixLam (AnnLam colon) pat <$> expr

--------------------------------------------------------------------------------
-- Expressions

expr :: Parser Expr
expr = letExpr <|> ifExpr <|> assertExpr <|> withExpr <|> lambda <|> operators

letExpr :: Parser Expr
letExpr = do
  l <- keyword "let"
  bs <- many binding
  i <- keyword "in"
  NixLet (AnnLet l i) bs <$> expr

ifExpr :: Parser Expr
ifExpr = do
  i <- keyword "if"
  c <- expr
  t <- keyword "then"
  x <- expr
  e <- keyword "else"
  NixIf (AnnIf i t e) c x <$> expr

assertExpr :: Parser Expr
assertExpr = do
  a <- keyword "assert"
  c <- expr
  s <- symbol ";"
  NixAssert (AnnAssert a s) c <$> expr

withExpr :: Parser Expr
withExpr = do
  w <- keyword "with"
  scope <- expr
  s <- symbol ";"
  NixWith (AnnWith w s) scope <$> expr

-- | A term with an optional selection: @e.a.b or default@.
--
-- After a term without a selection, Nix reads @or@ as a variable that the
-- term is applied to, for compatibility with old code: @f or@ is
-- @f (or)@, and binds like a selection, so that @g f or@ is @g (f or)@.
term :: Parser Expr
term = do
  e <- simpleTerm
  optional (try ((,) <$> dot <*> attrPath)) >>= \case
    Nothing -> option e ((\t -> NixApp AnnApp e (NixVar (AnnVar t) "or")) <$> keyword "or")
    Just (d, p) -> do
      def <- optional ((,) <$> keyword "or" <*> term)
      pure (NixSelect (AnnSelect d (fst <$> def)) e p (snd <$> def))

-- | A term without selection.
simpleTerm :: Parser Expr
simpleTerm = path <|> (lookAhead anySingle >>= startingWith)
  where
    startingWith = \case
      '(' -> parens
      '{' -> set
      '[' -> list
      '<' -> try envPath
      '"' -> stringExpr
      '\'' -> stringExpr
      '.' -> float
      c
        | isDigit c -> float <|> integer
        | isIdentStart c -> wordLike c
      _ -> fail "unexpected character"
    parens = do
      open <- symbol "("
      e <- expr
      close <- symbol ")"
      pure (NixPar (AnnPar open close) e)
    set = do
      r <- optional (keyword "rec")
      open <- symbol "{"
      bs <- many binding
      close <- symbol "}"
      pure (NixSet (AnnSet r open close) (maybe NixSetNonRecursive (const NixSetRecursive) r) bs)
    list = do
      open <- symbol "["
      xs <- many term
      close <- symbol "]"
      pure (NixList (AnnList open close) xs)
    wordLike c
      | c == 'r' = try set <|> keywordOrVar c
      | otherwise = keywordOrVar c
    keywordOrVar = \case
      'n' -> keywordLiteral "null" NixNull <|> uriOrVar
      't' -> keywordLiteral "true" (NixBoolean True) <|> uriOrVar
      'f' -> keywordLiteral "false" (NixBoolean False) <|> uriOrVar
      _ -> uriOrVar
    uriOrVar = try uri <|> var

var :: Parser Expr
var = (\(x, t) -> NixVar (AnnVar t) x) <$> name

--------------------------------------------------------------------------------
-- Operators

operators :: Parser Expr
operators = makeExprParser term operatorTable

operatorTable :: [[Operator Parser Expr]]
operatorTable =
  [ [InfixL (pure (NixApp AnnApp))],
    [prefix (NixNegApp . AnnUnary <$> operator "-")],
    [Postfix ((\q p e -> NixHasAttr (AnnHasAttr q) e p) <$> operator "?" <*> attrPath)],
    [binary InfixR OpConcat],
    [binary InfixL OpMul, binary InfixL OpDiv],
    [binary InfixL OpAdd, binary InfixL OpSub],
    [prefix (NixNotApp . AnnUnary <$> operator "!")],
    [binary InfixR OpUpdate],
    [binary InfixN OpLT, binary InfixN OpLE, binary InfixN OpGT, binary InfixN OpGE],
    [binary InfixN OpEq, binary InfixN OpNEq],
    [binary InfixL OpAnd],
    [binary InfixL OpOr],
    [binary InfixR OpImpl],
    [binary InfixL OpPipeInto, binary InfixR OpPipeFrom]
  ]
  where
    binary fixity op = fixity ((\t -> NixBinApp (AnnBinApp t) op) <$> operator (binaryOpText op))
    -- A prefix operator can be repeated, as in @--1@ or @!!a@.
    prefix op = Prefix (foldr1 (.) <$> some op)

-- | An operator that is not the start of a longer one: @+@ but not the
-- first half of @++@.
operator :: Text -> Parser Tok
operator s = try (snd <$> lexeme (lookAhead (string s) *> notPath *> string s <* notFollowedBy (choice (string <$> longer))))
  where
    longer = [T.drop (T.length s) o | o <- "!" : "?" : fmap binaryOpText [minBound .. maxBound], s `T.isPrefixOf` o, o /= s]
