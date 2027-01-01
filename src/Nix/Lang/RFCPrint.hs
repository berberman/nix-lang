-- | A formatter that approximates
-- <https://github.com/NixOS/rfcs/blob/master/rfcs/0166-nix-formatting.md RFC 166>
-- (the style of @nixfmt@). It is not a replacement for nixfmt: see the
-- limitations below.
--
-- 'formatExpr' lays out syntax built by hand ("Nix.Lang.Types.Syn"):
--
-- > import Nix.Lang.RFCPrint (formatExpr)
-- > import Nix.Lang.Types.Syn
-- >
-- > formatExpr (mkSet [mkBinding "a" (mkInt 1), mkBinding "b" (mkList [mkInt 1, mkInt 2])])
-- > -- "{\n  a = 1;\n  b = [\n    1\n    2\n  ];\n}"
--
-- 'reformat' lays out parsed source the same way, but keeps its comments,
-- the blank lines between bindings and list elements, the spelling of
-- literals and strings, and whether lists, sets, @let@s and argument sets
-- were written on a single line (if they still fit). To print parsed source
-- as it was written, use "Nix.Lang.ExactPrint" instead.
--
-- Both keep the code as it is, but only part of the standard is implemented.
-- Among the differences from nixfmt: an application is never broken
-- between its arguments, so a long one can run past 100 columns, and the
-- arguments that span several lines stay on the line of the function,
-- where nixfmt puts each argument on a line of its own; parsed indented
-- strings are not re-indented. On code that nixfmt has formatted,
-- 'reformat' mostly gives it back unchanged; on other code, its output often
-- differs from nixfmt's, and reformatting it again can change it.
--
-- Names are printed as they are: a variable or an argument named @a b@
-- gives code that does not parse ('Nix.Lang.Edit.fromSyn' checks for this).
module Nix.Lang.RFCPrint
  ( formatExpr,
    formatFile,
    formatDoc,
    reformat,
    reformatExpr,
  )
where

import Data.List (intersperse)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Nix.Lang.Annotation
import Lens.Micro ((&), (.~), (^.))
import Nix.Lang.ExactPrint (ExactPrint, leadingTrivia, sourceSpan)
import Nix.Lang.Lexer
import Nix.Lang.Types
import Nix.Lang.Types.Ps (Binding, Expr, File (..), Formal, FuncPat, Ps)
import Nix.Lang.Types.Syn qualified as Syn
import Prettyprinter (Doc, LayoutOptions (..), PageWidth (..), Pretty (..), flatAlt, group, hardline, hsep, indent, layoutPretty, line, nest, nesting, parens, punctuate, vsep, (<+>))
import Prettyprinter.Render.Text (renderStrict)

-- | Format a syntax tree. Attribute names are quoted where they need to be,
-- and strings are escaped; other names are printed as they are.
formatExpr :: Syn.Expr -> Text
formatExpr = render . formatDoc

-- | Format a syntax tree as the contents of a file: the given comment lines
-- (each after @# @), then the expression, and a final line break, which
-- nixfmt expects.
--
-- > formatFile ["Generated, do not edit."] (mkSet [])
-- > -- "# Generated, do not edit.\n{ }\n"
formatFile :: [Text] -> Syn.Expr -> Text
formatFile comments e = foldMap (\l -> T.stripEnd ("# " <> l) <> "\n") (concatMap (T.splitOn "\n") comments) <> formatExpr e <> "\n"

-- | Format a syntax tree as a 'Doc', to be embedded in a larger document.
formatDoc :: Syn.Expr -> Doc ann
formatDoc = expr . reannotate (\_ _ -> freshAnn)

-- | Reformat a parsed file, keeping its comments. The result ends with a
-- newline.
reformat :: File -> Text
reformat (File e trailing) = render (root e <> fileEnd) <> "\n"
  where
    (sameLine, rest) = splitTrivia True trailing
    fileEnd = trailingComments sameLine <> rows rest

-- | Reformat a parsed expression, keeping its comments.
reformatExpr :: Expr -> Text
reformatExpr = render . root

render :: Doc ann -> Text
render = renderStrict . layoutPretty (LayoutOptions (AvailablePerLine 100 1))

root :: Expr -> Doc ann
root e = foldr leadingLine (expr (e & leadingTrivia .~ [])) (dropWhile isBlankRow ls)
  where
    (_, ls) = splitTrivia False (e ^. leadingTrivia)
    leadingLine BlankRow d = hardline <> d
    leadingLine (Row c) d = c <> hardline <> d

--------------------------------------------------------------------------------
-- Precedence

-- | How tightly an expression binds when it is printed. A selection with a
-- default is put in parentheses wherever an operand is expected, for
-- readability.
formatPrec :: Expr -> Prec
formatPrec = \case
  NixSelect _ _ _ (Just _) -> PrecLowest
  e -> exprPrec e

parenthesize :: Bool -> Doc ann -> Doc ann
parenthesize needed doc
  | needed = parens doc
  | otherwise = doc

-- | A subexpression, in parentheses if its position needs them.
sub :: Position -> Expr -> Doc ann
sub pos e = parenthesize (needsParens pos (formatPrec e)) (expr e)

-- | The operands of a chain of one operator, and the operator token in
-- front of each operand but the first.
operatorChain :: BinaryOp -> Expr -> (Expr, [(Tok, Expr)])
operatorChain op = go
  where
    go = \case
      NixBinApp (AnnBinApp t) op' l r | op' == op -> case opAssoc op of
        AssocLeft -> let (f, rest) = continue l in (f, rest <> [(t, r)])
        AssocRight -> let (f, rest) = continue r in (l, (t, f) : rest)
        AssocNone -> (l, [(t, r)])
      e -> (e, [])
    continue = \case
      e@(NixBinApp _ op' _ _) | op' == op -> go e
      e -> (e, [])

--------------------------------------------------------------------------------
-- Expressions

expr :: Expr -> Doc ann
expr = \case
  NixVar (AnnVar t) x -> tk t (pretty x)
  NixLit a l -> tk (litTok a) (pretty (literalSpelling (litSource a) l))
  NixPar (AnnPar o c) e -> tk o "(" <> expr e <> tk c ")"
  NixString (AnnString o c) NixIndented parts
    | Nothing <- tokSpan o,
      Just reindented <- reindent parts ->
        nesting (\i -> tk o "''" <> stringParts InIndented (reindented (i + 2) i) <> tk c "''")
  NixString (AnnString o c) kind parts ->
    let (delim, ctx) = stringDelimiter kind
     in tk o (pretty delim) <> stringParts ctx parts <> tk c (pretty delim)
  NixPath _ parts -> stringParts InPath parts
  NixEnvPath (AnnEnvPath t) p -> tk t ("<" <> pretty p <> ">")
  NixLam (AnnLam colon) pat body
    | setPatLayout pat == Multiline ->
        funcPat pat <> tk colon ":" <> newLine body
    | otherwise -> lambdaChain [(pat, colon)] body
  NixApp _ f x@(NixVar _ "or") -> sub OrFunction f <+> expr x
  e@NixApp {} -> application e
  e@(NixBinApp _ op _ _) ->
    let (first, rest) = operatorChain op e
        lastIndex = length rest
        side i
          | opAssoc op == AssocRight = if i == lastIndex then RightOf op else LeftOf op
          | otherwise = if i == 0 then LeftOf op else RightOf op
        operand i = \case
          -- nixfmt expands the lists of a chain that it splits.
          NixList a xs -> listExpr True a xs
          x -> sub (side i) x
        firstDoc = operand (0 :: Int) first
        ops = [tk t (pretty (binaryOpText op)) <+> operand i x | (i, (t, x)) <- zip [1 ..] rest]
     in case ops of
          -- After a multi-line left operand, the operator starts a new line.
          [o] | not (isPipe op) -> group (firstDoc <> line) <> o
          -- A pipe, or a longer chain of one operator such as @a ++ b ++ c@,
          -- is on one line if it fits; otherwise each operator starts a line.
          _ -> group (firstDoc <> foldMap (line <>) ops)
  NixNotApp (AnnUnary t) e -> tk t "!" <> sub NotOperand e
  NixNegApp (AnnUnary t) e -> tk t "-" <> (if startsWithPath e then " " else "") <> sub NegOperand e
  NixList a xs -> listExpr False a xs
  NixSet a recursive bs -> setExpr False a recursive bs
  NixLet a bs body -> letExpr False a bs body
  NixHasAttr (AnnHasAttr q) e p -> sub HasAttrOperand e <+> tk q "?" <+> attrPath p
  NixSelect (AnnSelect dot orTok) e p def ->
    parenthesize (needsParens Selected (formatPrec e) || literalBeforeDot e) (expr e)
      <> tk dot "."
      <> attrPath p
      <> foldMap (\d -> " " <> tkMaybe orTok "or" <+> sub Term d) def
  NixIf a c x y -> ifThenElse a c x y
  NixWith a scope body
    | forcesMultiline body -> withHeader a scope <> newLineWith multiline body
    | absorbable body -> withHeader a scope <+> expr body
    | otherwise -> group (withHeader a scope <> lineBefore body)
  NixAssert (AnnAssert a s) cond body ->
    tk a "assert" <+> expr cond <> tk s ";" <> newLine body

stringParts :: StringContext -> [NixStringPart Ps] -> Doc ann
stringParts ctx parts = mconcat (zipWith3 part parts (followers parts) lineIndents)
  where
    -- The indentation of the line each part starts on, if the string has
    -- broken the line before it.
    lineIndents = scanl (\i p -> maybe i Just (lastLineIndent p)) Nothing parts
    lastLineIndent = \case
      NixStringLiteral _ txt
        | T.any (== '\n') txt -> Just (T.length (T.takeWhile (== ' ') (T.takeWhileEnd (/= '\n') txt)))
      _ -> Nothing
    part p next indentation = case p of
      NixStringLiteral (AnnStringLiteral t src) txt -> tk t (raw (stringSpelling ctx next src txt))
      NixStringInterpol (AnnInterpol o c) x -> tk o "${" <> atIndent indentation (expr x) <> tk c "}"
    -- Lines inside an interpolation are indented relative to the line it is
    -- on, which may be indented more than the code around the string.
    atIndent = \case
      Just n -> \d -> nesting (\i -> nest (n - i) d)
      Nothing -> id

-- | Lambdas whose arguments fit on one line, such as @a: b: body@: the
-- arguments on one line, and the body after them or on the next line.
lambdaChain :: [(FuncPat, Tok)] -> Expr -> Doc ann
lambdaChain args = \case
  NixLam (AnnLam colon) pat body
    | setPatLayout pat == Inline,
      not (hasComments [pat ^. leadingTrivia]) ->
        lambdaChain ((pat, colon) : args) body
  body
    | absorbable body -> params <+> expr body
    | otherwise -> group (params <> lineBefore body)
  where
    params = hsep [funcPat p <> tk c ":" | (p, c) <- reverse args]

-- | Whether an expression stays next to an opening parenthesis or an @=@
-- when it spans several lines: it is absorbable, or ends with something
-- absorbable that starts on its first line.
hugs :: Expr -> Bool
hugs e =
  absorbable e || case e of
    NixApp _ _ x -> absorbable x
    NixLam _ pat body -> setPatLayout pat == Inline && hugs body
    NixWith _ _ body -> hugs body
    NixBinApp _ _ _ r -> absorbable r
    _ -> False

-- | Whether the value of a binding goes on the line after the @=@ when it
-- does not fit on the line of the @=@.
movesDown :: Expr -> Bool
movesDown = \case
  e@NixLam {} -> not (hugs e)
  NixBinApp _ op _ _ -> isPipe op
  NixIf {} -> True
  NixAssert {} -> True
  _ -> False

isPipe :: BinaryOp -> Bool
isPipe op = op == OpPipeInto || op == OpPipeFrom

-- | The lines of an indented string that was not parsed, indented anew: the
-- given indentation for the content, and another for the closing quotes.
--
-- Nix removes the indentation that the lines of an indented string share, so
-- this does not change the value of the string. The content starts on the
-- line after the opening quotes: a string that starts with a line break
-- loses its blank first line, which Nix ignores, and a string of several
-- lines that starts with text gets a line break in front, which Nix ignores
-- too (it counts the indentation of the first line like that of any other).
reindent :: [NixStringPart Ps] -> Maybe (Int -> Int -> [NixStringPart Ps])
reindent parts = case splitLines parts of
  firstLine : ls | isBlank firstLine -> anew ls
  ls@(firstLine : _ : _) | any hasText firstLine -> anew ls
  _ -> Nothing
  where
    anew ls = case [leadingSpaces l | l <- ls, not (isBlank l)] of
      [] -> Nothing
      indents ->
        let shared = minimum indents
            lastIndex = length ls - 1
            indented contentIndent closeIndent (n, l)
              | isBlank l && n == lastIndex = [Left (spaces closeIndent)]
              | isBlank l && leadingSpaces l <= shared = []
              | otherwise = Left (spaces contentIndent) : dropSpaces shared l
         in Just $ \contentIndent closeIndent ->
              joinLines ([] : fmap (indented contentIndent closeIndent) (zip [0 ..] ls))
    hasText = either (T.any (`notElem` [' ', '\t'])) (const True)
    spaces n = T.replicate n " "
    isBlank = all (either (T.all (== ' ')) (const False))
    leadingSpaces = \case
      Left t : _ -> T.length (T.takeWhile (== ' ') t)
      _ -> 0
    dropSpaces n = \case
      Left t : rest -> Left (T.drop n t) : rest
      l -> l

-- | The lines of a string: its literal text, split at line breaks, and its
-- interpolations.
splitLines :: [NixStringPart Ps] -> [[Either Text (NixStringPart Ps)]]
splitLines = foldr add [[]]
  where
    add p ls = case p of
      NixStringLiteral _ t -> mergeFirst (pure . Left <$> T.splitOn "\n" t) ls
      _ -> case ls of
        l : rest -> (Right p : l) : rest
        [] -> [[Right p]]
    -- The last segment continues the first line of what follows.
    mergeFirst segments ls = case (reverse segments, ls) of
      (lastSeg : before, l : rest) -> reverse before <> ((lastSeg <> l) : rest)
      _ -> segments <> ls

-- | The inverse of 'splitLines'.
joinLines :: [[Either Text (NixStringPart Ps)]] -> [NixStringPart Ps]
joinLines = merge . concat . intersperse [Left "\n"]
  where
    merge = \case
      Left a : Left b : rest -> merge (Left (a <> b) : rest)
      Left a : rest
        | T.null a -> merge rest
        | otherwise -> NixStringLiteral freshAnn a : merge rest
      Right p : rest -> p : merge rest
      [] -> []

-- | Whether an operand of @-@ starts with a path, which would take in the
-- @-@: @-./a@ is a path.
startsWithPath :: Expr -> Bool
startsWithPath = \case
  NixPath {} -> True
  NixApp _ f _ -> startsWithPath f
  _ -> False

-- | Whether nixfmt puts an expression in parentheses before a @.@: numbers,
-- paths and URIs, even where the dot would not be read as part of them.
literalBeforeDot :: Expr -> Bool
literalBeforeDot = \case
  NixPath {} -> True
  NixLit _ (NixInteger _) -> True
  NixLit _ (NixFloat _) -> True
  NixLit _ (NixUri _) -> True
  _ -> False

withHeader :: AnnWith -> Expr -> Doc ann
withHeader (AnnWith w s) scope = tk w "with" <+> expr scope <> tk s ";"

application :: Expr -> Doc ann
application e
  | any forcesMultiline args = foldl (<+>) (sub Function f) (argument <$> args)
  | otherwise = group (sub Function f <+> hsep (argument <$> args))
  where
    (f, args) = spine e []
    spine g'@(NixApp _ g x) acc | not (isOrApp g') = spine g (x : acc)
    spine g acc = (g, acc)
    argument x
      | forcesMultiline x =
          if needsParens Term (formatPrec x)
            then vsep ["(", indent 2 (multiline x), ")"]
            else multiline x
      | otherwise = sub Term x

-- | @if@, on one line if it fits. An @else if@ chain has every branch on
-- lines of its own.
ifThenElse :: AnnIf -> Expr -> Expr -> Expr -> Doc ann
ifThenElse a@(AnnIf i t e) c x y = case y of
  NixIf {} -> chain (tk i "if") a c x y
  _ -> group (tk i "if" <+> expr c <+> tk t "then" <+> expr x <+> tk e "else" <+> expr y)
  where
    chain ifDoc (AnnIf _ t' e') c' x' y' =
      ifDoc <+> expr c' <+> tk t' "then" <> nest 2 (hardline <> expr x') <> hardline <> case y' of
        NixIf a'@(AnnIf i' _ _) c'' x'' y'' -> chain (tk e' "else" <+> tk i' "if") a' c'' x'' y''
        _ -> tk e' "else" <> nest 2 (hardline <> expr y')

-- | Whether an expression is laid out on several lines when it is an
-- argument, the value of a binding or the body of @with@: a non-empty set or
-- @let@, unless it was on one line in the source.
forcesMultiline :: Expr -> Bool
forcesMultiline = \case
  NixSet a _ bs -> not (null bs) && sourceLayout (setOpen a) (tokSpan (setClose a)) /= Just Inline
  NixLet a bs body -> not (null bs) && sourceLayout (inTok a) (sourceSpan body) /= Just Inline
  _ -> False

-- | Whether an expression can follow a token on the same line even when it
-- spans several lines, as the body of @x: { ... }@ does.
absorbable :: Expr -> Bool
absorbable = \case
  NixSet {} -> True
  NixList {} -> True
  NixString _ NixIndented _ -> True
  NixPar {} -> True
  _ -> False

-- | Start a new line for an expression, keeping the comments and blank lines
-- in front of it.
newLine :: Expr -> Doc ann
newLine = newLineWith expr

newLineWith :: (Expr -> Doc ann) -> Expr -> Doc ann
newLineWith fmt e = rows (ls <> [Row (fmt (e & leadingTrivia .~ []))])
  where
    (_, ls) = splitTrivia False (e ^. leadingTrivia)

-- | A space before an expression, or a new line if the enclosing group does
-- not fit on one line. Comments in front of the expression force a new line;
-- a blank line in front of it is kept when there is a new line.
lineBefore :: Expr -> Doc ann
lineBefore e
  | hasComments [e ^. leadingTrivia] = newLine e
  | any isBlankRow ls = flatAlt (rawNewline <> hardline) " " <> expr e'
  | otherwise = line <> expr e'
  where
    (_, ls) = splitTrivia False (e ^. leadingTrivia)
    e' = e & leadingTrivia .~ []

-- | One of two layouts: on one line if that fits, on several otherwise.
oneLineOr :: Doc ann -> Doc ann -> Doc ann
oneLineOr multi single = group (flatAlt multi single)

-- | Lay out a set or a @let@ on several lines.
multiline :: Expr -> Doc ann
multiline = \case
  NixSet a recursive bs -> setExpr True a recursive bs
  NixLet a bs body -> letExpr True a bs body
  e -> expr e

--------------------------------------------------------------------------------
-- Containers

data Layout = Inline | Multiline
  deriving (Eq)

-- | Whether two tokens were on the same line in the source.
sourceLayout :: Tok -> Maybe SrcSpan -> Maybe Layout
sourceLayout open close = case (tokSpan open, close) of
  (Just a, Just b)
    | locLine (spanStart a) == locLine (spanStart b) -> Just Inline
    | otherwise -> Just Multiline
  _ -> Nothing

listExpr :: Bool -> AnnList -> [Expr] -> Doc ann
listExpr isOperand (AnnList o c) xs = case xs of
  [] | noComments -> tk o "[" <+> tk c "]"
  _ | layout == Inline && noComments -> oneLineOr multi (tk o "[" <+> hsep (element <$> xs) <+> tk c "]")
  _ -> multi
  where
    multi = block (tk o "[") (containerRows items (tokTrivia c)) "]"
    items = item element <$> xs
    layout = fromMaybe fresh (sourceLayout o (tokSpan c))
    -- Code that was not parsed is laid out as nixfmt lays out code written
    -- on one line: a list of one element stays on one line if it fits,
    -- unless it is an operand.
    fresh = case xs of
      [_] | not isOperand -> Inline
      _ -> Multiline
    noComments = not (hasComments (fmap fst items <> [tokTrivia c]))
    element = sub Term

setExpr :: Bool -> AnnSet -> NixSetIsRecursive -> [Binding] -> Doc ann
setExpr forced (AnnSet r o c) recursive bs = case bs of
  [] | noComments -> prefix <> tk o "{" <+> tk c "}"
  _ | layout == Inline && noComments -> oneLineOr multi (prefix <> tk o "{" <+> hsep (binding <$> bs) <+> tk c "}")
  _ -> multi
  where
    multi = block (prefix <> tk o "{") (containerRows items (tokTrivia c)) "}"
    items = item binding <$> bs
    prefix = case recursive of
      NixSetRecursive -> tkMaybe r "rec" <> " "
      NixSetNonRecursive -> mempty
    layout
      | forced = Multiline
      | otherwise = fromMaybe Multiline (sourceLayout o (tokSpan c))
    noComments = not (hasComments (fmap fst items <> [tokTrivia c]))

letExpr :: Bool -> AnnLet -> [Binding] -> Expr -> Doc ann
letExpr forced (AnnLet l i) bs body
  | layout == Inline && noComments = oneLineOr multi (tk l "let" <+> hsep (binding <$> bs) <+> tk i "in" <+> expr body)
  | otherwise = multi
  where
    multi = block (tk l "let") (containerRows items (tokTrivia i)) "in" <> newLine body
    items = item binding <$> bs
    layout
      | null bs = Multiline
      | forced = Multiline
      | otherwise = fromMaybe Multiline (sourceLayout i (sourceSpan body))
    noComments = not (hasComments (fmap fst items <> [tokTrivia i]))

--------------------------------------------------------------------------------
-- Bindings

binding :: Binding -> Doc ann
binding = \case
  NixNormalBinding (AnnBinding eq semi) p e
    | NixLet {} <- e,
      forcesMultiline e ->
        attrPath p <+> tk eq "=" <> nest 2 (newLineWith multiline e) <> tk semi ";"
    -- As a value, @with lib; { ... }@ stays on the line of the @=@.
    | NixWith a scope body <- e,
      absorbable body ->
        attrPath p <+> tk eq "=" <+> withHeader a scope <+> expr body <> tk semi ";"
    | movesDown e -> attrPath p <+> tk eq "=" <> group (nest 2 (lineBefore e)) <> tk semi ";"
    | otherwise -> attrPath p <+> tk eq "=" <+> expr e <> tk semi ";"
  NixInheritBinding (AnnInherit kw parenToks semi) scope keys
    | layout == Multiline -> multi
    | otherwise -> oneLineOr multi (inherit <> names <> tk semi ";")
    where
      layout = case sourceLayout kw (tokSpan semi) of
        Just l -> l
        Nothing
          | length keys >= 4 -> Multiline
          | otherwise -> Inline
      multi = inherit <> nest 2 (rows (Row . attrKey <$> keys) <> hardline <> tk semi ";")
      inherit = tk kw "inherit" <> foldMap scopeDoc scope
      scopeDoc s = case parenToks of
        Just (o, c) -> " " <> tk o "(" <> expr s <> tk c ")"
        Nothing -> " (" <> expr s <> ")"
      names = case keys of
        [] -> mempty
        _ -> " " <> hsep (attrKey <$> keys)

attrPath :: NixAttrPath Ps -> Doc ann
attrPath (NixAttrPath (AnnAttrPath dots) (k :| ks)) =
  attrKey k <> mconcat (zipWith (\d key -> tk d "." <> attrKey key) (dots <> repeat (freshTok [])) ks)

attrKey :: NixAttrKey Ps -> Doc ann
attrKey = \case
  NixStaticAttrKey (AnnStaticKey t) name -> tk t (pretty (attrNameSpelling name))
  NixDynamicStringAttrKey (AnnString o c) parts -> tk o "\"" <> stringParts InDoubleQuoted parts <> tk c "\""
  NixDynamicInterpolAttrKey (AnnInterpol o c) e -> tk o "${" <> expr e <> tk c "}"

--------------------------------------------------------------------------------
-- Function arguments

setPatLayout :: FuncPat -> Layout
setPatLayout = \case
  NixSetPat (AnnSetPat o c ell) _ _ formals
    | hasComments (maybe [] tokTrivia ell : tokTrivia c : fmap (^. leadingTrivia) formals <> fmap commaTrivia formals) -> Multiline
    | null formals -> Inline
    | otherwise -> fromMaybe Multiline (sourceLayout o (tokSpan c))
  NixVarPat {} -> Inline

funcPat :: FuncPat -> Doc ann
funcPat = \case
  NixVarPat (AnnVarPat t) x -> tk t (pretty x)
  pat@(NixSetPat (AnnSetPat o c ell) ellipses asPat formals) -> case asPat of
    Just a@(NixSetPatAs _ NixSetPatAsLeading _) -> setPatAs a <> params
    Just a@(NixSetPatAs _ NixSetPatAsTrailing _) -> params <> setPatAs a
    Nothing -> params
    where
      hasEllipsis = ellipses == NixSetPatEllipsis
      params = case setPatLayout pat of
        Inline -> case formals of
          [] | hasEllipsis -> tk o "{" <+> tkMaybe ell "..." <+> tk c "}"
          [] -> tk o "{" <+> tk c "}"
          _ -> tk o "{" <+> hsep (punctuate "," ((formal <$> formals) <> [tkMaybe ell "..." | hasEllipsis])) <+> tk c "}"
        Multiline ->
          let -- The trivia in front of a comma goes with what follows the
              -- comma, so that a comment after a formal stays after it,
              -- whether the comma came before or after the comment.
              carried = [] : fmap commaTrivia formals
              items = zipWith (\t (l, d) -> (t <> l, d <> ",")) carried (item formal <$> formals)
              leftover = last carried
              ellipsis = [(leftover <> maybe [] tokTrivia ell, "...") | hasEllipsis]
              closing = (if hasEllipsis then id else (leftover <>)) (tokTrivia c)
           in block (tk o "{") (containerRows (items <> ellipsis) closing) "}"

-- | The trivia in front of the comma after a formal.
commaTrivia :: Formal -> Trivia
commaTrivia (NixFormal a _ _) = maybe [] tokTrivia (formalComma a)

formal :: Formal -> Doc ann
formal (NixFormal (AnnFormal name q _) x def) =
  tk name (pretty x) <> foldMap (\d -> " " <> tkMaybe q "?" <+> expr d) def

setPatAs :: NixSetPatAs Ps -> Doc ann
setPatAs (NixSetPatAs (AnnSetPatAs name at) loc x) = case loc of
  NixSetPatAsLeading -> tk name (pretty x) <> tk at "@"
  NixSetPatAsTrailing -> tk at "@" <> tk name (pretty x)

--------------------------------------------------------------------------------
-- Comments and blank lines

-- | A line on its own: a blank line, a comment, or an item of a multi-line
-- container.
data Row ann = BlankRow | Row (Doc ann)

isBlankRow :: Row ann -> Bool
isBlankRow = \case
  BlankRow -> True
  Row _ -> False

-- | Split the trivia in front of a token into the comments on the line of
-- the previous token (if there is one), and the lines that follow: blank
-- lines and comments.
splitTrivia :: Bool -> Trivia -> (Trivia, [Row ann])
splitTrivia afterToken trivia
  | afterToken = let (same, rest) = break (== Newline) trivia in (filter isComment same, go 0 rest)
  | otherwise = ([], go 0 trivia)
  where
    -- Count the line breaks since the last comment: two make a blank line.
    go :: Int -> Trivia -> [Row ann]
    go n = \case
      [] -> [BlankRow | n >= 2]
      Newline : rest -> go (n + 1) rest
      c : rest
        | isComment c -> [BlankRow | n >= 2] <> (Row (comment c) : go 0 rest)
        | otherwise -> go n rest

-- | An item of a container: the trivia in front of it, and the item printed
-- without that trivia.
item :: (ExactPrint a) => (a -> Doc ann) -> a -> (Trivia, Doc ann)
item fmt x = (x ^. leadingTrivia, fmt (x & leadingTrivia .~ []))

-- | The body of a container, given its items and the trivia in front of its
-- closing token: the comments on the line of the opening token, and the
-- rows, which are the items with the comments and blank lines around them,
-- then the comments before the closing token.
--
-- Comments on the same line as the end of an item stay there; other
-- comments go on lines of their own.
containerRows :: [(Trivia, Doc ann)] -> Trivia -> (Trivia, [Row ann])
containerRows items final = (openingLine, concat (zipWith3 row befores (snd <$> items) afters) <> closing)
  where
    splits@((openingLine, firstLines) :| rest) = splitTrivia True <$> NE.prependList (fmap fst items) (final :| [])
    befores = firstLines : fmap snd rest
    afters = fmap fst rest
    closing = snd (NE.last splits)
    row before doc after = before <> [Row (doc <> trailingComments after)]

hasComments :: [Trivia] -> Bool
hasComments = any (any isComment)

-- | A multi-line container: the opening line, its rows indented, and the
-- closing line. Comments on the line of the opening token stay there.
block :: Doc ann -> (Trivia, [Row ann]) -> Doc ann -> Doc ann
block open (openingLine, body) close = open <> trailingComments openingLine <> nest 2 (rows body) <> hardline <> close

-- | Rows, each on a new line. A blank line before a row is kept, but blank
-- lines at the end are dropped.
rows :: [Row ann] -> Doc ann
rows = go False
  where
    go _ [] = mempty
    go _ (BlankRow : rest) = go True rest
    go blank (Row d : rest) = (if blank then rawNewline else mempty) <> hardline <> d <> go False rest

-- | The given comments, each after a space.
trailingComments :: Trivia -> Doc ann
trailingComments = foldMap (\c -> " " <> comment c)

-- | A comment; other trivia prints as nothing.
comment :: TriviaItem -> Doc ann
comment = \case
  LineComment c -> "#" <> pretty c
  BlockComment c -> "/*" <> raw c <> "*/"
  _ -> mempty

-- | A token, after the comments in front of it.
tk :: Tok -> Doc ann -> Doc ann
tk t doc = foldr before doc (filter isComment (tokTrivia t))
  where
    before c rest = case c of
      LineComment _ -> comment c <> hardline <> rest
      _ -> comment c <+> rest

tkMaybe :: Maybe Tok -> Doc ann -> Doc ann
tkMaybe = maybe id tk

-- | Text that may contain line breaks, which are kept as they are: neither
-- indented nor turned into spaces.
raw :: Text -> Doc ann
raw = mconcat . intersperse rawNewline . fmap pretty . T.splitOn "\n"

rawNewline :: Doc ann
rawNewline = nesting (\i -> nest (negate i) hardline)
