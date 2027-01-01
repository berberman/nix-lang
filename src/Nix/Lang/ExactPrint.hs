-- | Printing parsed Nix code back as text, keeping its layout and comments.
--
-- A file from "Nix.Lang.Parser" prints back unchanged, byte for byte. After
-- an edit, what was not edited prints as it was, comments included, except
-- for the spaces and parentheses that the edited code needs next to it:
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- >
-- > import Data.Text (Text)
-- > import Nix.Lang.Edit
-- > import Nix.Lang.ExactPrint (exactPrint)
-- > import Nix.Lang.Parser (ParseError, parseFile)
-- > import Nix.Lang.Types.Syn (mkText)
-- >
-- > bump :: Text -> Either ParseError Text
-- > bump src = do
-- >   file <- parseFile "default.nix" src
-- >   pure (exactPrint (replace (root . attr ["version"]) (mkText "2.0") file))
--
-- turns
--
-- > {
-- >   pname = "hello";
-- >   version = "1.0"; # stable
-- > }
--
-- into
--
-- > {
-- >   pname = "hello";
-- >   version = "2.0"; # stable
-- > }
--
-- = Trivia
--
-- Every token of a parsed tree keeps the whitespace and comments in front
-- of it, its /trivia/ (see t'Tok'), and a t'File' keeps the trivia after its
-- last token. Printing writes the trivia of each token, then its text. A
-- node takes the comments above it wherever it is moved, and its
-- 'leadingTrivia' is what separates it from the code before it.
--
-- Indentation is stored as an 'Indent', counted from the indentation of the
-- line on which the enclosing node starts. The tokens of
--
-- > {
-- >   a = [
-- >     1
-- >   ];
-- > }
--
-- have this trivia, @a@ counting from the line of @{@, and @1@ and @]@ from
-- the line of @[@:
--
-- > {  []
-- > a  [Newline, Indent 2]
-- > =  [Whitespace " "]
-- > [  [Whitespace " "]
-- > 1  [Newline, Indent 2]
-- > ]  [Newline, Indent 0]
-- > ;  []
-- > }  [Newline, Indent 0]
--
-- The list therefore follows its surroundings when it is moved. Put in
-- place of the @0@ in
--
-- > {
-- >   outer = {
-- >     inner = 0;
-- >   };
-- > }
--
-- it prints as
--
-- > {
-- >   outer = {
-- >     inner = [
-- >       1
-- >     ];
-- >   };
-- > }
--
-- Only spaces count as indentation; tabs are kept as they are. The lines of
-- a multi-line string or block comment belong to one token, and are not
-- re-indented.
--
-- = Edited trees
--
-- The tree decides what is printed; annotations supply trivia and spellings
-- where they still fit. Literals and strings keep their spelling unless
-- their value changes: incrementing @a@ in @{ a = 007; b = 1.50; }@ prints
-- @{ a = 8; b = 1.50; }@.
--
-- Tokens the tree needs are made up, and tokens it no longer needs are
-- dropped. This turns @x.a@ into @x.a or null@:
--
-- > addDefault :: Expr -> Expr
-- > addDefault (NixSelect ann e path Nothing) = NixSelect ann e path (Just (fromSyn mkNull))
-- > addDefault e = e
--
-- Parentheses are added where the tree needs them ('addParens'): replacing
-- the @x@ in @f x@ with @1 + 2@ prints @f (1 + 2)@. A space is added
-- between two tokens that would otherwise be read differently, such as @f@
-- and @x@, @x:@ and @y@ (a URI), or @a@ and @./b@ (one path). Tokens that
-- were next to each other in the source are taken to still fit together,
-- unless they plainly do not; this is why code parsed from another text
-- must forget its spans ('forgetSpans') before it is put into a tree.
--
-- A few trees cannot be printed as Nix at all, such as a variable named
-- @a b@, or the variable @or@ anywhere but as an argument (@f or@).
--
-- Code built with "Nix.Lang.Types.Syn" is laid out by
-- 'Nix.Lang.Edit.fromSyn', and then indented like moved code.
--
-- = Implementation
--
-- Printing, and every query and change of tokens here, is 'exactTraverse'
-- with a different t'Visitor'. The parser only records where each token is;
-- 'attachTrivia' fills in the trivia from the source with the same
-- traversal and the same indentation rule, so that a parsed file prints
-- back unchanged.
module Nix.Lang.ExactPrint
  ( -- * Printing
    exactPrint,
    exactPrintTokens,

    -- * Trivia in front of a node
    leadingTrivia,

    -- * Source locations
    sourceSpan,
    forgetSpans,

    -- * Traversing tokens
    ExactPrint (..),
    Visitor (..),
    Spacing (..),
    tokens,
    attachTrivia,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Control.Monad.State.Strict (MonadState (get, put), MonadTrans (lift), State, StateT, evalStateT, execState, gets, modify')
import Data.Char (isDigit)
import Data.Foldable (asum)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isNothing)
import Data.Semigroup (Max (..), Min (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder qualified as TB
import Lens.Micro (Lens', Traversal', foldMapOf, lens, mapAccumLOf, over, (&), (.~), (^.), (^?))
import Nix.Lang.Annotation
import Nix.Lang.Lexer
import Nix.Lang.Types
import Nix.Lang.Types.Ps

--------------------------------------------------------------------------------
-- The traversal

-- | What to do at each token and around each node, in some 'Applicative':
-- t'Data.Functor.Const.Const' for queries, t'Data.Functor.Identity.Identity'
-- or 'State' for changes.
data Visitor f = Visitor
  { -- | Visit a token, given the text it prints as.
    visitToken :: Spacing -> Text -> Tok -> f Tok,
    -- | Visit a syntax node.
    visitNode :: forall b. f b -> f b,
    -- | Visit the trivia at the end of a file.
    visitEnd :: Trivia -> f Trivia
  }

-- | Whether a token may be separated from the token before it.
data Spacing
  = -- | An ordinary token. If edits leave it with no trivia right after a
    -- token it would run into (as with @f@ followed by @x@), the printer puts
    -- a space in between.
    Separate
  | -- | A token inside a string or a path, which is printed as is: literal
    -- text, the @${@ of an interpolation, and the closing quotes.
    Glued
  deriving (Show, Eq)

-- | Syntax that can be printed exactly.
class ExactPrint a where
  -- | Traverse the tokens of a value in source order, and rebuild it from
  -- what the visitor gives back.
  --
  -- An instance wraps every syntax node in 'visitNode', and visits the
  -- tokens the node owns and its children in the order they appear in the
  -- source, giving each token the text it prints as. A token the tree needs
  -- but the annotation lacks is visited as a fresh one ('freshTok').
  --
  -- 'tokens' is this traversal with a visitor that sees only the tokens.
  -- A visitor also sees the trivia at the end of a file. The comments in a
  -- node, in source order:
  --
  -- > comments :: (ExactPrint a) => a -> Trivia
  -- > comments = getConst . exactTraverse (Visitor (\_ _ t -> Const (filter isComment (tokTrivia t))) id (Const . filter isComment))
  exactTraverse :: (Applicative f) => Visitor f -> a -> f a

  -- | Add the parentheses that subexpressions need in order to be read back
  -- as the same tree. Parsed trees never need any; edited trees might.
  addParens :: a -> a

instance ExactPrint File where
  exactTraverse v (File e trailing) = File <$> exactTraverse v e <*> visitEnd v trailing
  addParens (File e trailing) = File (addParens e) trailing

instance ExactPrint (NixExpr Ps) where
  addParens = parenthesize Anywhere
  exactTraverse v =
    visitNode v . \case
      NixVar (AnnVar t) x -> (\t' -> NixVar (AnnVar t') x) <$> tok v x t
      NixLit a l -> (\t' -> NixLit a {litTok = t'} l) <$> tok v (literalSpelling (litSource a) l) (litTok a)
      NixPar (AnnPar o c) e ->
        (\o' e' c' -> NixPar (AnnPar o' c') e') <$> tok v "(" o <*> go e <*> tok v ")" c
      NixString (AnnString o c) kind parts ->
        let (delim, ctx) = stringDelimiter kind
         in (\o' parts' c' -> NixString (AnnString o' c') kind parts')
              <$> tok v delim o
              <*> stringParts v ctx parts
              <*> visitToken v Glued delim c
      NixPath a parts -> NixPath a <$> stringParts v InPath parts
      NixEnvPath (AnnEnvPath t) p -> (\t' -> NixEnvPath (AnnEnvPath t') p) <$> tok v ("<" <> p <> ">") t
      NixLam (AnnLam c) pat body ->
        (\pat' c' body' -> NixLam (AnnLam c') pat' body') <$> exactTraverse v pat <*> tok v ":" c <*> go body
      NixApp a f x -> NixApp a <$> go f <*> go x
      NixBinApp (AnnBinApp t) op l r ->
        (\l' t' r' -> NixBinApp (AnnBinApp t') op l' r') <$> go l <*> tok v (binaryOpText op) t <*> go r
      NixNotApp (AnnUnary t) e -> (\t' e' -> NixNotApp (AnnUnary t') e') <$> tok v "!" t <*> go e
      NixNegApp (AnnUnary t) e -> (\t' e' -> NixNegApp (AnnUnary t') e') <$> tok v "-" t <*> go e
      NixList (AnnList o c) xs ->
        (\o' xs' c' -> NixList (AnnList o' c') xs') <$> tok v "[" o <*> traverse go xs <*> tok v "]" c
      NixSet (AnnSet r o c) recursive bindings ->
        let -- When @rec@ is added or removed, the trivia in front of the set moves
            -- to the new first token.
            (r', o') = case (recursive, r) of
              (NixSetRecursive, Nothing) -> (Just (freshTok (tokTrivia o)), o {tokTrivia = [Whitespace " "]})
              (NixSetNonRecursive, Just rt) -> (Nothing, o {tokTrivia = tokTrivia rt})
              _ -> (r, o)
         in (\r'' o'' bindings' c' -> NixSet (AnnSet r'' o'' c') recursive bindings')
              <$> traverse (tok v "rec") r'
              <*> tok v "{" o'
              <*> traverse (exactTraverse v) bindings
              <*> tok v "}" c
      NixLet (AnnLet l i) bindings body ->
        (\l' bindings' i' body' -> NixLet (AnnLet l' i') bindings' body')
          <$> tok v "let" l
          <*> traverse (exactTraverse v) bindings
          <*> tok v "in" i
          <*> go body
      NixHasAttr (AnnHasAttr q) e path ->
        (\e' q' path' -> NixHasAttr (AnnHasAttr q') e' path') <$> go e <*> tok v "?" q <*> exactTraverse v path
      NixSelect (AnnSelect dot orTok) e path def ->
        (\e' dot' path' (orTok', def') -> NixSelect (AnnSelect dot' orTok') e' path' def')
          <$> go e
          <*> tok v "." dot
          <*> exactTraverse v path
          <*> case def of
            Nothing -> pure (Nothing, Nothing)
            Just d -> (\o d' -> (Just o, Just d')) <$> tokOr v [Whitespace " "] "or" orTok <*> go d
      NixIf (AnnIf i t e) c x y ->
        (\i' c' t' x' e' y' -> NixIf (AnnIf i' t' e') c' x' y')
          <$> tok v "if" i
          <*> go c
          <*> tok v "then" t
          <*> go x
          <*> tok v "else" e
          <*> go y
      NixWith (AnnWith w s) scope body ->
        (\w' scope' s' body' -> NixWith (AnnWith w' s') scope' body')
          <$> tok v "with" w
          <*> go scope
          <*> tok v ";" s
          <*> go body
      NixAssert (AnnAssert a s) cond body ->
        (\a' cond' s' body' -> NixAssert (AnnAssert a' s') cond' body')
          <$> tok v "assert" a
          <*> go cond
          <*> tok v ";" s
          <*> go body
    where
      go = exactTraverse v

-- | A part on its own is printed as it was spelled in its string, whichever
-- kind of string that was; edited text is printed as in a double-quoted
-- string.
instance ExactPrint (NixStringPart Ps) where
  exactTraverse v p = stringPart v ctx Glued NextEnd p
    where
      ctx = case p of
        NixStringLiteral (AnnStringLiteral _ src) txt
          | decodeStringLiteral InDoubleQuoted src /= txt,
            decodeStringLiteral InIndented src == txt ->
              InIndented
        _ -> InDoubleQuoted
  addParens = parenthesizeChildren

instance ExactPrint (NixAttrKey Ps) where
  addParens = parenthesizeChildren
  exactTraverse v =
    visitNode v . \case
      NixStaticAttrKey (AnnStaticKey t) name ->
        (\t' -> NixStaticAttrKey (AnnStaticKey t') name) <$> tok v (attrNameSpelling name) t
      NixDynamicStringAttrKey (AnnString o c) parts ->
        (\o' parts' c' -> NixDynamicStringAttrKey (AnnString o' c') parts')
          <$> tok v "\"" o
          <*> stringParts v InDoubleQuoted parts
          <*> visitToken v Glued "\"" c
      NixDynamicInterpolAttrKey (AnnInterpol o c) e ->
        (\o' e' c' -> NixDynamicInterpolAttrKey (AnnInterpol o' c') e')
          <$> tok v "${" o
          <*> exactTraverse v e
          <*> tok v "}" c

instance ExactPrint (NixAttrPath Ps) where
  addParens = parenthesizeChildren
  exactTraverse v (NixAttrPath (AnnAttrPath dots) (k :| ks)) =
    visitNode v $
      (\k' rest -> let (dots', ks') = unzip rest in NixAttrPath (AnnAttrPath dots') (k' :| ks'))
        <$> exactTraverse v k
        <*> traverse
          (\(dot, key) -> (,) <$> tok v "." dot <*> exactTraverse v key)
          (zip (dots <> repeat (freshTok [])) ks)

instance ExactPrint (NixBinding Ps) where
  addParens = parenthesizeChildren
  exactTraverse v =
    visitNode v . \case
      NixNormalBinding (AnnBinding eq semi) path e ->
        (\path' eq' e' semi' -> NixNormalBinding (AnnBinding eq' semi') path' e')
          <$> exactTraverse v path
          <*> tok v "=" eq
          <*> exactTraverse v e
          <*> tok v ";" semi
      NixInheritBinding (AnnInherit kw parens semi) scope keys ->
        (\kw' (parens', scope') keys' semi' -> NixInheritBinding (AnnInherit kw' parens' semi') scope' keys')
          <$> tok v "inherit" kw
          <*> case scope of
            Nothing -> pure (Nothing, Nothing)
            Just s ->
              let (o, c) = fromMaybe (freshTok [Whitespace " "], freshTok []) parens
               in (\o' s' c' -> (Just (o', c'), Just s')) <$> tok v "(" o <*> exactTraverse v s <*> tok v ")" c
          <*> traverse (exactTraverse v) keys
          <*> tok v ";" semi

instance ExactPrint (NixFuncPat Ps) where
  addParens = parenthesizeChildren
  exactTraverse v =
    visitNode v . \case
      NixVarPat (AnnVarPat t) x -> (\t' -> NixVarPat (AnnVarPat t') x) <$> tok v x t
      NixSetPat (AnnSetPat o c ell) ellipses asPat formals ->
        (\as1 o' formals' ell' c' as2 -> NixSetPat (AnnSetPat o' c' ell') ellipses (as1 <|> as2) formals')
          <$> asPart NixSetPatAsLeading
          <*> tok v "{" o
          <*> traverse (uncurry (formal v)) (zip needsComma formals)
          <*> case ellipses of
            NixSetPatEllipsis -> Just <$> tokOr v [Whitespace " "] "..." ell
            NixSetPatNoEllipsis -> pure Nothing
          <*> tok v "}" c
          <*> asPart NixSetPatAsTrailing
        where
          asPart loc = case asPat of
            Just a@(NixSetPatAs _ loc' _) | loc == loc' -> Just <$> exactTraverse v a
            _ -> pure Nothing
          -- A comma is required after every formal but the last one, and after
          -- the last one too when @...@ follows.
          needsComma = (True <$ drop 1 formals) <> [ellipses == NixSetPatEllipsis]

instance ExactPrint (NixFormal Ps) where
  exactTraverse v = formal v False
  addParens = parenthesizeChildren

instance ExactPrint (NixSetPatAs Ps) where
  addParens = id
  exactTraverse v (NixSetPatAs (AnnSetPatAs name at) loc x) =
    visitNode v $ case loc of
      NixSetPatAsLeading ->
        (\name' at' -> NixSetPatAs (AnnSetPatAs name' at') loc x) <$> tok v x name <*> tok v "@" at
      NixSetPatAsTrailing ->
        (\at' name' -> NixSetPatAs (AnnSetPatAs name' at') loc x) <$> tok v "@" at <*> tok v x name

formal :: (Applicative f) => Visitor f -> Bool -> NixFormal Ps -> f (NixFormal Ps)
formal v needComma (NixFormal (AnnFormal name q comma) x def) =
  visitNode v $
    (\name' (q', def') comma' -> NixFormal (AnnFormal name' q' comma') x def')
      <$> tok v x name
      <*> case def of
        Nothing -> pure (Nothing, Nothing)
        Just d -> (\q' d' -> (Just q', Just d')) <$> tokOr v [Whitespace " "] "?" q <*> exactTraverse v d
      <*> if needComma
        then Just <$> tokOr v [] "," comma
        else traverse (tok v ",") comma

-- | The parts of a string or a path. The first part of a path starts a new
-- token, while string contents follow the opening quote.
stringParts :: (Applicative f) => Visitor f -> StringContext -> [NixStringPart Ps] -> f [NixStringPart Ps]
stringParts v ctx parts = sequenceA (zipWith3 (stringPart v ctx) spacing (followers parts) parts)
  where
    spacing = (if ctx == InPath then Separate else Glued) : repeat Glued

stringPart :: (Applicative f) => Visitor f -> StringContext -> Spacing -> Next -> NixStringPart Ps -> f (NixStringPart Ps)
stringPart v ctx spacing next =
  visitNode v . \case
    NixStringLiteral (AnnStringLiteral t src) txt ->
      let spelling = stringSpelling ctx next src txt
       in (\t' -> NixStringLiteral (AnnStringLiteral t' spelling) txt) <$> visitToken v spacing spelling t
    NixStringInterpol (AnnInterpol o c) e ->
      (\o' e' c' -> NixStringInterpol (AnnInterpol o' c') e')
        <$> visitToken v spacing "${" o
        <*> exactTraverse v e
        <*> tok v "}" c

tok :: Visitor f -> Text -> Tok -> f Tok
tok v = visitToken v Separate

-- | A token that may have to be made up, with the given trivia.
tokOr :: Visitor f -> Trivia -> Text -> Maybe Tok -> f Tok
tokOr v trivia txt = tok v txt . fromMaybe (freshTok trivia)

--------------------------------------------------------------------------------
-- Parentheses

-- | Add parentheses where an expression would not be read back as itself.
parenthesize :: Position -> NixExpr Ps -> NixExpr Ps
parenthesize pos e
  | needsParens pos (exprPrec e') = withParens e'
  | otherwise = e'
  where
    e' = case e of
      NixApp a f x
        | isOrApp e -> NixApp a (parenthesize OrFunction f) x
        | otherwise -> NixApp a (parenthesize Function f) (parenthesize Term x)
      NixBinApp a op l r -> NixBinApp a op (parenthesize (LeftOf op) l) (parenthesize (RightOf op) r)
      NixNotApp a x -> NixNotApp a (parenthesize NotOperand x)
      NixNegApp a x -> NixNegApp a (parenthesize NegOperand x)
      NixList a xs -> NixList a (parenthesize Term <$> xs)
      NixHasAttr a x p -> NixHasAttr a (parenthesize HasAttrOperand x) (addParens p)
      NixSelect a x p d ->
        let x' = parenthesize Selected x
            -- A dot right after a number or a path would be read as part of it.
            x''
              | null (tokTrivia (selectDot a)) && absorbsDot x' = withParens x'
              | otherwise = x'
         in NixSelect a x'' (addParens p) (parenthesize Term <$> d)
      _ -> parenthesizeChildren e

-- | 'addParens' for syntax with expressions inside.
parenthesizeChildren :: (HasChildren f) => f Ps -> f Ps
parenthesizeChildren = over children (parenthesize Anywhere)

withParens :: NixExpr Ps -> NixExpr Ps
withParens e = NixPar (AnnPar (freshTok (e ^. leadingTrivia)) (freshTok [])) (e & leadingTrivia .~ [])

-- | Whether a @.@ right after an expression would be read as part of it, as
-- in @./a.b@, @1.b@ (the float @1.@, then @b@) or @https://a.b@. Integers
-- spelled with a leading @0@, and floats, which have their dot already, do
-- not take another.
absorbsDot :: NixExpr Ps -> Bool
absorbsDot = \case
  NixPath {} -> True
  NixLit a l@(NixInteger _) -> case T.uncons (literalSpelling (litSource a) l) of
    Just (c, _) -> isDigit c && c /= '0'
    Nothing -> False
  NixLit _ (NixUri _) -> True
  _ -> False

--------------------------------------------------------------------------------
-- Indentation
--
-- The anchor of a node is the indentation of the line its first token is
-- on. An 'Indent' counts from the innermost anchor that is already fixed.

-- | The indentation of the current line, and whether only spaces have been
-- seen on it so far.
data Line = Line !Int !Bool

-- | Where printing, or reading the source, has got to, as far as
-- indentation goes: the current line, and the anchors of the open nodes,
-- innermost first. 'Nothing' is the anchor of a node that has not reached
-- its first token yet.
data Indentation = Indentation !Line ![Maybe Int]

startIndentation :: Indentation
startIndentation = Indentation (Line 0 True) []

-- | Visit a node, given how to change the indentation in the state. The
-- anchor of the node is fixed at its first token.
inNode :: (Monad m) => ((Indentation -> Indentation) -> m ()) -> m b -> m b
inNode change m = change enter *> m <* change leave
  where
    enter (Indentation l as) = Indentation l (Nothing : as)
    leave (Indentation l as) = Indentation l (drop 1 as)

-- | The indentation that an 'Indent' in front of the next token counts from.
indentBase :: Indentation -> Int
indentBase (Indentation _ as) = fromMaybe 0 (asum as)

-- | Arrive at a token, after the trivia in front of it: the pending anchors
-- are fixed at the indentation of its line.
atToken :: Indentation -> Indentation
atToken (Indentation l@(Line n _) as) = Indentation l ((Just n <$ pending) <> fixed)
  where
    (pending, fixed) = span isNothing as

-- | Move past some text.
advance :: Text -> Indentation -> Indentation
advance t (Indentation l as) = Indentation (T.foldl' step l t) as
  where
    step (Line n atStart) = \case
      '\n' -> Line 0 True
      ' ' | atStart -> Line (n + 1) True
      _ -> Line n False

--------------------------------------------------------------------------------
-- Printing

data PrintState = PrintState
  { psOutput :: !TB.Builder,
    -- | The number of characters printed so far.
    psLength :: !Int,
    -- | For each token printed so far, latest first: where it came from in
    -- the source, and the number of characters printed up to its end.
    psTokens :: ![(Maybe SrcSpan, Int)],
    psLastChar :: !(Maybe Char),
    -- | The last token, if nothing was printed after it.
    psLastToken :: !(Maybe Text),
    -- | What the last token was.
    psLastKind :: !TokenKind,
    -- | Whether the tokens printed last, with nothing in between, end with
    -- what Nix would read as the start of a URI, as in @a+b@ or @x:@.
    psScheme :: !Scheme,
    -- | The braces that are open, innermost first: whether each is an
    -- interpolation in a path.
    psBraces :: ![Bool],
    psIndentation :: !Indentation
  }

initialPrintState :: PrintState
initialPrintState =
  PrintState
    { psOutput = mempty,
      psLength = 0,
      psTokens = [],
      psLastChar = Nothing,
      psLastToken = Nothing,
      psLastKind = OtherToken,
      psScheme = NoScheme,
      psBraces = [],
      psIndentation = startIndentation
    }

-- | What a token is, as far as running into the next one is concerned.
data TokenKind
  = -- | An identifier or a keyword.
    WordToken
  | NumberToken
  | -- | A path, or a part of one.
    PathToken
  | UriToken
  | -- | The division operator.
    SlashToken
  | OtherToken
  deriving (Eq)

-- | How far the tokens printed last go towards a URI.
data Scheme
  = NoScheme
  | -- | A scheme, such as @https@ or @a+b@.
    Scheme
  | -- | A scheme and a colon, as in @x:@ (the start of a lambda).
    SchemeColon
  deriving (Eq)

-- | The kind of a token that is not glued to the one before it.
classify :: Text -> TokenKind
classify t = case T.uncons t of
  Just (c, _)
    | t == "/" -> SlashToken
    | isUri -> UriToken
    | isPath -> PathToken
    | isIdentStart c -> WordToken
    | isDigit c || (c == '.' && T.any isDigit t) -> NumberToken
  _ -> OtherToken
  where
    isPath = T.any (== '/') t && t /= "/" && t /= "//" && T.all (\c -> isPathChar c || c == '/' || c == '~') t
    isUri = case T.break (== ':') t of
      (scheme, rest) ->
        maybe False (isAsciiLetter . fst) (T.uncons scheme)
          && T.all isSchemeChar scheme
          && T.length rest > 1
          && T.all isUriChar rest

-- | The scheme after a token is printed: a token of scheme characters
-- extends a scheme or starts one with a letter, and a colon ends one.
nextScheme :: Scheme -> Text -> Scheme
nextScheme scheme txt
  | txt == ":" = if scheme == Scheme then SchemeColon else NoScheme
  | T.all isSchemeChar txt = case T.uncons txt of
      Just (c, _) | scheme == Scheme || isAsciiLetter c -> Scheme
      _ -> NoScheme
  | otherwise = NoScheme

-- | Whether a token printed right after the last one might be read
-- differently: the token's text, and whether the two were next to each
-- other in the source.
--
-- The first rules are for tokens that Nix never reads as two when they are
-- next to each other, as with @f@ and @x@, or @x:@ and @y@ (a URI); they
-- hold even for tokens that were next to each other in the source, which an
-- edit may have changed (as in @a+b@ to @a/b@). The others may be too
-- careful, as with @a@ and @/@, which are fine in @a/ b@: they only apply
-- to tokens that were not next to each other in the source.
runsInto :: PrintState -> Bool -> Text -> Bool
runsInto s adjacentInSource txt = case (psLastChar s, T.uncons txt) of
  (Just a, Just (b, _)) -> always b || (not adjacentInSource && careful a b)
  _ -> False
  where
    next = classify txt
    always b = continuesLast b || takesInPath b || takesInScheme || afterScheme b
    -- The last token goes on: @f@ and @x@, @./a@ and @.b@, @/@ and @b@ (a
    -- path) or @*@ (a comment).
    continuesLast b = case psLastKind s of
      WordToken -> isIdentChar b
      PathToken -> isPathChar b || b == '/'
      UriToken -> isUriChar b
      SlashToken -> isPathChar b || b == '/' || b == '*'
      _ -> False
    -- A path takes in the path characters in front of it, as in @a+./b@, but
    -- @~/b@ does not.
    takesInPath b = next == PathToken && maybe False (T.all isPathChar) (psLastToken s) && (isPathChar b || b == '/')
    -- A URI takes in a scheme in front of it, as in @a+https://x.org@.
    takesInScheme = next == UriToken && psScheme s == Scheme
    -- @x:y@ is a URI.
    afterScheme b = psScheme s == SchemeColon && isUriChar b
    careful a b =
      (psLastKind s == NumberToken && (isIdentStart b || isDigit b || b == '.'))
        -- @a/b@ is a path, and @<a>@ a search path.
        || (isPathChar a && b == '/')
        || (a == '<' && isPathChar b)
        || (next `elem` [PathToken, UriToken] && isPathChar a)
        || (a == ':' && isUriChar b)

-- | Print syntax exactly as described by its annotations.
--
-- For a tree that came out of the parser, this reproduces the source text.
-- Parentheses are added where an edited tree needs them to be read back as
-- the same tree.
exactPrint :: (ExactPrint a) => a -> Text
exactPrint = fst . exactPrintTokens

-- | Print like 'exactPrint', and also give, for each token in order, the
-- span it was parsed from and the length of the output up to its end. The
-- output for a token is everything printed since the previous token: the
-- whitespace and comments in front of it, and its text.
exactPrintTokens :: (ExactPrint a) => a -> (Text, [(Maybe SrcSpan, Int)])
exactPrintTokens x = (TL.toStrict (TB.toLazyText (psOutput s)), reverse (psTokens s))
  where
    s = execState (exactTraverse printer (addParens x)) initialPrintState

printer :: Visitor (State PrintState)
printer =
  Visitor
    { visitToken = \spacing txt t -> do
        anchor <- gets (indentBase . psIndentation)
        commentAfterSlash (tokTrivia t)
        mapM_ (emitTrivia anchor) (tokTrivia t)
        when (spacing == Separate && null (tokTrivia t)) (separate t txt)
        modify' $ \s -> s {psIndentation = atToken (psIndentation s)}
        emit txt
        modify' $ \s -> s {psTokens = (tokSpan t, psLength s) : psTokens s}
        unless (T.null txt) $
          modify' (\s -> track spacing txt s {psLastToken = Just txt, psScheme = nextScheme (psScheme s) txt})
        pure t,
      visitNode = inNode (\f -> modify' (\s -> s {psIndentation = f (psIndentation s)})),
      visitEnd = \trivia -> mapM_ (emitTrivia 0) trivia >> pure trivia
    }
  where
    emit txt = case T.unsnoc txt of
      Nothing -> pure ()
      Just (_, lastChar) ->
        modify' $ \s ->
          s
            { psOutput = psOutput s <> TB.fromText txt,
              psLength = psLength s + T.length txt,
              psLastChar = Just lastChar,
              psIndentation = advance txt (psIndentation s)
            }
    -- Print something other than a token, which ends what the last tokens
    -- could run into.
    emitBetween txt = unless (T.null txt) $ do
      emit txt
      modify' $ \s -> s {psLastToken = Nothing, psLastKind = OtherToken, psScheme = NoScheme}
    emitTrivia anchor item =
      emitBetween $ case item of
        Whitespace ws -> ws
        Newline -> "\n"
        Indent n -> T.replicate (max 0 (anchor + n)) " "
        LineComment c -> "#" <> c
        BlockComment c -> "/*" <> c <> "*/"
    -- Two tokens with nothing in between would be read differently if they
    -- run into each other, as in @f@ and @x@ or @x:@ and @y@.
    separate t txt = do
      s <- get
      let adjacentInSource = case (psTokens s, tokSpan t) of
            ((Just before, _) : _, Just sp) -> locOffset (spanEnd before) == locOffset (spanStart sp)
            _ -> False
      when (runsInto s adjacentInSource txt) (emitBetween " ")
    -- A comment right after a slash, a path or a URI would be read as part of
    -- it, as in @a //* c */ b@.
    commentAfterSlash = \case
      BlockComment _ : _ -> do
        s <- get
        when (psLastChar s == Just '/' || psLastKind s `elem` [PathToken, UriToken]) (emitBetween " ")
      _ -> pure ()
    -- The kind of the token just printed. The parts of a path are glued
    -- together, and an interpolation in a path is followed by more of it.
    track spacing txt s = case spacing of
      Glued
        | txt == "${" -> s {psLastKind = OtherToken, psBraces = (psLastKind s == PathToken) : psBraces s}
        | otherwise -> s {psLastKind = if psLastKind s == PathToken then PathToken else OtherToken}
      Separate
        | txt == "}" -> case psBraces s of
            inPath : rest -> s {psLastKind = if inPath then PathToken else OtherToken, psBraces = rest}
            [] -> s {psLastKind = OtherToken}
        | txt == "{" || txt == "${" -> s {psLastKind = OtherToken, psBraces = False : psBraces s}
        | otherwise -> s {psLastKind = classify txt}

--------------------------------------------------------------------------------
-- Attaching trivia

data AttachState = AttachState
  { asRest :: !Text,
    asLoc :: !SrcLoc,
    asIndentation :: !Indentation
  }

-- | Fill in the trivia, and the line and column numbers, of a freshly parsed
-- tree.
--
-- The parser records where each token is (as character offsets) but not what
-- lies between tokens. Given the source text, this assigns each token the
-- text since the previous one, which must consist of whitespace and comments.
--
-- Every token must have a span, and tokens must not overlap in the order of
-- 'exactTraverse'; otherwise, or if the text between two tokens is not
-- whitespace and comments, this fails with a message.
attachTrivia :: (ExactPrint a) => Text -> a -> Either Text a
attachTrivia src x = evalStateT (exactTraverse attacher x) (AttachState src startLoc startIndentation)

attacher :: Visitor (StateT AttachState (Either Text))
attacher =
  Visitor
    { visitToken = \_ _ t -> case tokSpan t of
        Nothing -> lift (Left "token without a source span")
        Just (SrcSpan start end) -> do
          s <- get
          let gapLength = locOffset start - locOffset (asLoc s)
          when (gapLength < 0) $
            lift (Left ("token out of order at offset " <> T.pack (show (locOffset start))))
          let (gap, rest) = T.splitAt gapLength (asRest s)
              (text, rest') = T.splitAt (locOffset end - locOffset start) rest
              anchor = indentBase (asIndentation s)
              start' = advanceLoc (asLoc s) gap
              end' = advanceLoc start' text
          trivia <- lift (lexTrivia False gap)
          put
            AttachState
              { asRest = rest',
                asLoc = end',
                asIndentation = advance text (atToken (advance gap (asIndentation s)))
              }
          pure Tok {tokTrivia = relativeTo anchor <$> trivia, tokSpan = Just (SrcSpan start' end')},
      visitNode = inNode (\f -> modify' (\s -> s {asIndentation = f (asIndentation s)})),
      visitEnd = \_ -> gets asRest >>= lift . lexTrivia True
    }
  where
    relativeTo anchor = \case
      Indent n -> Indent (n - anchor)
      item -> item

--------------------------------------------------------------------------------
-- Queries

-- | The tokens of a node, in source order.
--
-- > -- Whether there is a comment in an expression.
-- > hasComment :: Expr -> Bool
-- > hasComment = anyOf (tokens . to tokTrivia . folded) isComment
tokens :: (ExactPrint a) => Traversal' a Tok
tokens f = exactTraverse (Visitor (\_ _ t -> f t) id pure)

-- | The trivia in front of the first token of a node.
--
-- The trivia is printed as it is: a 'LineComment' must be followed by a
-- 'Newline', or it would comment out the token.
leadingTrivia :: (ExactPrint a) => Lens' a Trivia
leadingTrivia = lens (maybe [] tokTrivia . (^? tokens)) setFirst
  where
    setFirst x trivia = snd (mapAccumLOf tokens (\isFirst t -> (False, if isFirst then t {tokTrivia = trivia} else t)) True x)

-- | Forget where the tokens of a node were parsed from, as if the node had
-- been made by an edit. Code parsed from one text must forget its spans
-- before it is put into a tree parsed from another, or its spans would be
-- taken for places in that other text: by 'sourceSpan' (and so by
-- 'Nix.Lang.Edit.enclosing'), by "Nix.Lang.TextEdit", and by the printer
-- when it decides whether two tokens need a space between them.
forgetSpans :: (ExactPrint a) => a -> a
forgetSpans = over tokens (\t -> t {tokSpan = Nothing})

-- | The part of the source a node was parsed from, if it was parsed: from
-- the start of its first parsed token to the end of its last, by position in
-- the source, which need not be the order of the tokens in an edited node.
sourceSpan :: (ExactPrint a) => a -> Maybe SrcSpan
sourceSpan = fmap (\(Min start, Max end) -> SrcSpan start end) . foldMapOf tokens (fmap (\sp -> (Min (spanStart sp), Max (spanEnd sp))) . tokSpan)
