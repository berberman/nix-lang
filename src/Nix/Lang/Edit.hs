{-# LANGUAGE ViewPatterns #-}

-- | Editing parsed Nix code while keeping its layout and comments.
--
-- Parts of a tree are reached with the lenses and traversals here, used
-- with the operators of "Lens.Micro" (or of @lens@):
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- >
-- > import Data.Text (Text)
-- > import Lens.Micro
-- > import Nix.Lang.Edit
-- > import Nix.Lang.ExactPrint (exactPrint)
-- > import Nix.Lang.Parser (ParseError, parseFile)
-- > import Nix.Lang.Types.Syn (mkText)
-- >
-- > -- Given default.nix:
-- > --
-- > -- { stdenv }:
-- > -- stdenv.mkDerivation {
-- > --   pname = "hello";
-- > --   version = "1.0"; # keep me
-- > -- }
-- >
-- > bump :: Text -> Either ParseError Text
-- > bump src = do
-- >   file <- parseFile "default.nix" src
-- >   pure . exactPrint $ file & root . lamBody . appArgument %~ setAttr ["version"] (mkText "2.0")
-- >
-- > -- Only the version changes: version = "2.0"; # keep me
--
-- When a value is replaced, the replacement takes over the whitespace and
-- comments in front of the value it replaces ('replace', 'modify'). New
-- bindings and list elements are laid out like their neighbours.
--
-- The functions that put code into a tree ('replace', 'setAttr',
-- 'insertBinding' and so on) take either pass ('Pass'):
--
-- * Code built with "Nix.Lang.Types.Syn" is laid out by "Nix.Lang.RFCPrint"
--   ('fromSyn'), and multi-line code is indented to fit where it is put.
--   This calls 'error' for a tree that cannot be written as Nix, such as a
--   variable named @a b@.
-- * Parsed code keeps its layout, its comments and the spelling of its
--   literals and strings. This is for code moved within the tree, as when
--   wrapping an expression in @lib.mkIf cond@, or sorting a list. Parsed
--   code from another text must forget its spans first
--   ('Nix.Lang.ExactPrint.forgetSpans' says why), as code from
--   "Nix.Lang.QQ" has.
--
-- Edits that do not apply (such as setting an attribute of something that
-- is not a set) leave the tree unchanged; use 'Lens.Micro.has' to find out
-- beforehand, or 'attempt'. 'deleteWhere' gives 'Nothing' if there is
-- nothing to delete.
--
-- For code actions, 'enclosing' finds the node under a cursor, by the
-- source it was parsed from, and "Nix.Lang.TextEdit" turns the edited file
-- into the text edits to send:
--
-- > -- Delete the binding under the cursor.
-- > deleteHere :: Range -> File -> Maybe [TextEdit]
-- > deleteHere cursor file = do
-- >   b <- file ^? enclosing @Binding cursor
-- >   file' <- traverseOf root (deleteWhere @Binding ((== sourceSpan b) . sourceSpan)) file
-- >   pure (textEdits file file')
--
-- Optics that only look at the structure of a tree, such as 'children' and
-- 'lamBody', work on trees built with "Nix.Lang.Types.Syn" as well.
--
-- 'modify' is also the name of a function of @mtl@; import this module
-- qualified if they clash.
module Nix.Lang.Edit
  ( -- * Finding code by position
    Range (..),
    covers,
    enclosing,
    enclosingWhere,

    -- * Replacing
    replace,
    modify,
    attempt,
    Pass,
    Node (fromSyn),

    -- * Attribute sets
    attr,
    setAttr,
    removeAttr,

    -- * Bindings
    bindings,
    bindingAt,
    bindingValue,
    bindingKeys,
    keyName,
    inheritScope,
    insertBinding,
    appendBinding,
    deleteBinding,
    insertInherited,

    -- * Deleting anywhere
    Item,
    deleteWhere,

    -- * Function arguments
    formals,
    formalName,
    formalDefault,
    insertFormal,
    appendFormal,
    deleteFormal,

    -- * Lists
    elements,
    elementAt,
    insertElement,
    appendElement,
    deleteElement,

    -- * Literals
    literal,
    int,
    bool,
    string,

    -- * Subexpressions
    root,
    lamPat,
    lamBody,
    letBody,
    appFunction,
    appArgument,
    ifCondition,
    ifThen,
    ifElse,
    withScope,
    withBody,
    assertCondition,
    assertBody,
    selectSubject,
    selectDefault,
    parenthesized,
    HasChildren (..),
  )
where

import Control.Applicative ((<|>))
import Control.Monad.State.Strict (State, evalState, state)
import Data.Data (Data, cast, eqT, gfoldl, gmapQ)
import Data.Foldable (toList)
import Data.Functor.Compose (Compose (..))
import Data.List (findIndex, findIndices, isPrefixOf, stripPrefix)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Monoid (Any (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Type.Equality ((:~:) (..))
import Lens.Micro
import Nix.Lang.Annotation
import Nix.Lang.ExactPrint (ExactPrint, forgetSpans, leadingTrivia, sourceSpan)
import Nix.Lang.Lexer (isOrApp, isPlainIdentifier)
import Nix.Lang.Parser (parseErrorMessage, parseExpr)
import Nix.Lang.RFCPrint (formatExpr)
import Nix.Lang.Types
import Nix.Lang.Types.Ps
import Nix.Lang.Types.Syn qualified as Syn

--------------------------------------------------------------------------------
-- Finding code by position

-- | A part of the source, given by offsets in characters from its start (as
-- in 'locOffset'). A cursor is a range that starts where it ends.
--
-- Use "Nix.Lang.TextEdit" to convert positions from the Language Server
-- Protocol.
data Range = Range
  { rangeStart :: !Int,
    rangeEnd :: !Int
  }
  deriving (Show, Eq)

-- | Whether a node was parsed from source that includes a range. A cursor
-- right before or after a node counts as being on it.
--
-- Spans always refer to the source the tree was parsed from, so this still
-- works on edited trees: a node made by an edit spans the parsed nodes
-- inside it, and a node made from scratch covers nothing.
covers :: (ExactPrint a) => Range -> a -> Bool
covers (Range s e) x = case sourceSpan x of
  Just (SrcSpan a b) -> locOffset a <= s && e <= locOffset b
  Nothing -> False

-- | The innermost node of type @a@ that 'covers' a range: the expression,
-- binding, attribute key, formal argument and so on under a cursor or
-- around a selection. There is at most one: a cursor between two nodes
-- that touch, as in @a=1;b=2;@, is taken to be on the second.
--
-- > -- The binding under the cursor.
-- > file ^? enclosing @Binding (Range 42 42)
enclosing :: (Data a, ExactPrint a, Data s) => Range -> Traversal' s a
enclosing = enclosingWhere (const True)

-- | The innermost node of type @a@ that satisfies a predicate and 'covers'
-- a range, such as the closest set around a cursor.
enclosingWhere :: forall a s. (Data a, ExactPrint a, Data s) => (a -> Bool) -> Range -> Traversal' s a
enclosingWhere p r (f :: a -> g a) = go
  where
    go :: forall b. (Data b) => b -> g b
    go x = maybe (pure x) (`follow` x) (search x)
    -- Where the innermost match is, as the positions of the parts to go
    -- into; the last one, if two touch the range.
    search :: forall b. (Data b) => b -> Maybe [Int]
    search x
      | not (mayContain x) = Nothing
      | otherwise = case [i : path | (i, Just path) <- zip [0 ..] (gmapQ search x)] of
          [] | isMatch x -> Just []
          [] -> Nothing
          paths -> Just (last paths)
    follow :: forall b. (Data b) => [Int] -> b -> g b
    follow [] x = case eqT @a @b of
      Just Refl -> f x
      Nothing -> pure x
    follow (i : path) x = evalState (getCompose (gfoldl part (Compose . pure . pure) x)) (0 :: Int)
      where
        part :: forall d e. (Data d) => Compose (State Int) g (d -> e) -> d -> Compose (State Int) g e
        part c d = Compose $ do
          c' <- getCompose c
          n <- state (\n -> (n, n + 1))
          pure (c' <*> if n == i then follow path d else pure d)
    isMatch :: forall b. (Data b) => b -> Bool
    isMatch x = case eqT @a @b of
      Just Refl -> matches x
      Nothing -> False
    matches x = p x && covers r x
    -- Tokens and text contain no nodes, and neither does a node that does
    -- not cover the range.
    mayContain :: forall b. (Data b) => b -> Bool
    mayContain x =
      isNothing (eqT @b @Tok)
        && isNothing (eqT @b @Text)
        && fromMaybe True (asNode (covers r) x)

-- | Apply a function to a value if it is a syntax node.
asNode :: forall b c. (Data b) => (forall n. (ExactPrint n) => n -> c) -> b -> Maybe c
asNode k x =
  (k <$> (cast x :: Maybe Expr))
    <|> (k <$> (cast x :: Maybe Binding))
    <|> (k <$> (cast x :: Maybe AttrPath))
    <|> (k <$> (cast x :: Maybe AttrKey))
    <|> (k <$> (cast x :: Maybe FuncPat))
    <|> (k <$> (cast x :: Maybe Formal))
    <|> (k <$> (cast x :: Maybe StringPart))

--------------------------------------------------------------------------------
-- Replacing

-- | Replace every focus. Unlike with 'Lens.Micro.set', the replacement
-- takes over the whitespace and comments in front of what it replaces.
replace :: (Pass p, Node f) => ASetter' s (f Ps) -> f p -> s -> s
replace l new = modify l (const (toPs new))

-- | Apply a function to every focus, like 'Lens.Micro.over'. The result
-- takes over the whitespace and comments in front of the original.
modify :: (ExactPrint a) => ASetter' s a -> (a -> a) -> s -> s
modify l f = l %~ \old -> f old `inPlaceOf` old

-- | Like 'modify', with a function that may fail. The result is 'Nothing'
-- if there is no focus, or if the function fails on one.
--
-- > attempt (enclosing @Binding range) toInherit file
attempt :: (ExactPrint a) => Traversal' s a -> (a -> Maybe a) -> s -> Maybe s
attempt l f s
  | has l s = traverseOf l (\old -> (`inPlaceOf` old) <$> f old) s
  | otherwise = Nothing

-- | A node with the whitespace and comments in front of another.
inPlaceOf :: (ExactPrint a) => a -> a -> a
inPlaceOf new old = new & leadingTrivia .~ old ^. leadingTrivia

-- | The passes whose code can be put into a parsed tree. Parsed code ('Ps')
-- goes in as it is, with its layout and comments; code built with
-- "Nix.Lang.Types.Syn" is laid out by "Nix.Lang.RFCPrint" first (see
-- 'fromSyn').
class Pass p where
  toPs :: (Node f) => f p -> f Ps

instance Pass Ps where
  toPs = id

instance Pass Syn.Syn where
  toPs = fromSyn

-- | The nodes that can be built with "Nix.Lang.Types.Syn" and put into a
-- parsed tree: expressions, bindings, function arguments and formal
-- arguments.
class (ExactPrint (f Ps)) => Node f where
  -- | Bring in code built with "Nix.Lang.Types.Syn", laid out by
  -- "Nix.Lang.RFCPrint". The editing functions that take code do this
  -- themselves; this is for when a parsed value is needed, as with
  -- 'Lens.Micro.set'.
  --
  -- This calls 'error' for code that cannot be written as Nix, such as a
  -- variable named @a b@ or a path with a space in it.
  --
  -- The result has no source spans, like any code made by an edit.
  fromSyn :: f Syn.Syn -> f Ps

instance Node NixExpr where
  fromSyn = fromSynExpr

instance Node NixBinding where
  fromSyn b = case fromSynExpr (Syn.mkSet [b]) of
    NixSet _ _ [b'] -> b' & leadingTrivia .~ []
    _ -> unexpectedOutput

instance Node NixFuncPat where
  fromSyn pat = case fromSynExpr (Syn.mkLam pat (Syn.mkVar "x")) of
    NixLam _ pat' _ -> pat' & leadingTrivia .~ []
    _ -> unexpectedOutput

instance Node NixFormal where
  fromSyn b = case fromSynExpr (Syn.mkLam (Syn.mkSetPat NixSetPatNoEllipsis Nothing [b]) (Syn.mkVar "x")) of
    NixLam _ (NixSetPat _ _ _ [b']) _ -> b' & leadingTrivia .~ [] & comma .~ Nothing
    _ -> unexpectedOutput

unexpectedOutput :: a
unexpectedOutput = error "Nix.Lang.Edit.fromSyn: unexpected formatter output"

fromSynExpr :: Syn.Expr -> Expr
fromSynExpr e = case validate e of
  Just problem -> error ("Nix.Lang.Edit.fromSyn: " <> problem)
  Nothing -> case parseExpr (formatExpr e) of
    Right x -> forgetSpans x
    Left err -> error ("Nix.Lang.Edit.fromSyn: formatted code does not parse:\n" <> parseErrorMessage err)

-- | What makes a tree impossible to write as Nix, if anything: names that
-- are not identifiers, the variable @or@ anywhere but as in @f or@, floats
-- that are not finite, and paths, URIs and search paths that would not be
-- read back as such.
validate :: Syn.Expr -> Maybe String
validate e0 = listToMaybe (misplacedOr <> concatMap problems exprs)
  where
    exprs = e0 ^.. cosmosOf children
    misplacedOr =
      ["the variable or can only be an argument, as in f or" | length [() | NixVar () "or" <- exprs] /= length (filter isOrApp exprs)]
    problems = \case
      NixVar () x -> name "variable" x
      NixLam () (NixVarPat () x) _ -> name "argument" x
      NixLam () (NixSetPat () _ as fs) _ ->
        concat [name "argument" x | NixSetPatAs () _ x <- toList as] <> concat [name "argument" x | NixFormal () x _ <- fs]
      NixLit () (NixFloat d)
        | isNaN d || isInfinite d -> [show d <> " cannot be written as a Nix float"]
      e@(NixLit () (NixUri u)) -> readsBack "URI" u e
      NixPath () parts ->
        -- Only literal parts can fail to read back, so each interpolation
        -- becomes a variable.
        let e = Syn.mkInterpolatedPath (coalesce [if isInterpol p then Syn.mkInterpol (Syn.mkVar "x") else p | p <- parts])
         in readsBack "path" (formatExpr e) e
      e@(NixEnvPath () p) -> readsBack "search path" ("<" <> p <> ">") e
      _ -> []
    name what x
      | isPlainIdentifier x = []
      | otherwise = [show x <> " is not a valid " <> what <> " name"]
    readsBack what code e = case parseExpr code of
      Right e' | normalize (toSyn e') == normalize e -> []
      _ -> [show code <> " is not a valid " <> what]
    normalize = \case
      NixPath () parts -> NixPath () (coalesce parts)
      e -> e
    isInterpol = \case
      NixStringInterpol {} -> True
      NixStringLiteral {} -> False
    -- Adjacent literals are one literal, and empty ones are nothing.
    coalesce = \case
      NixStringLiteral () a : NixStringLiteral () b : rest -> coalesce (NixStringLiteral () (a <> b) : rest)
      NixStringLiteral () a : rest | T.null a -> coalesce rest
      p : rest -> p : coalesce rest
      [] -> []

--------------------------------------------------------------------------------
-- Attribute sets

-- | The value of an attribute of a set, or of a @let@, given its path.
--
-- The path is followed through nested sets, however it is spelled:
-- @attr ["a", "b"]@ finds the @1@ in each of @{ a.b = 1; }@,
-- @{ a = { b = 1; }; }@ and @{ a = rec { b = 1; }; }@, but not in
-- @{ a = let b = 1; in b; }@. @attr []@ focuses on the expression itself.
attr :: [Text] -> Traversal' Expr Expr
attr [] = id
attr path = bindings . value
  where
    value :: Traversal' Binding Expr
    value f b = case staticPath b >>= (`stripPrefix` path) of
      Just [] -> bindingValue f b
      Just rest -> (bindingValue . filtered isSet . attr rest) f b
      Nothing -> pure b

-- | Set an attribute of a set or a @let@, adding it if it is missing, so
-- that the result defines it once.
--
-- * A binding of the path is given the new value.
-- * Otherwise, a binding of a part of the path whose value is a set gets
--   the rest of the path: setting @["a", "b", "c"]@ in @{ a = { }; }@ gives
--   @{ a = { b.c = ...; }; }@.
-- * Otherwise, the attribute replaces the bindings inside it (setting
--   @["a"]@ in @{ a.b = 1; a.c = 2; }@ gives @{ a = ...; }@), or the name
--   in an @inherit@, or is added at the end.
--
-- The tree is unchanged if the attribute cannot be set this way: if a part
-- of the path is bound to something other than a set, as in setting
-- @["a", "b"]@ in @{ a = f x; }@, or is inherited, or if the expression is
-- not a set or a @let@.
setAttr :: (Pass p) => [Text] -> NixExpr p -> Expr -> Expr
setAttr path = setAttrPs path . toPs

setAttrPs :: [Text] -> Expr -> Expr -> Expr
setAttrPs [] _ e = e
setAttrPs path@(name : rest) v e
  | Just i <- findIndex (== Just path) paths = replace (bindingAt i . bindingValue) v e
  | (i, rest') : _ <- [(i, r) | (i, Just ks) <- zip [0 ..] paths, Just r <- [stripPrefix ks path]] =
      e & bindingAt i . bindingValue . filtered isSet %~ setAttrPs rest' v
  | any inherited bs = if null rest then appendBinding new (removeAttr path e) else e
  | otherwise = case findIndices (maybe False (path `isPrefixOf`)) paths of
      [] -> appendBinding new e
      i : is -> replace (bindingAt i) new (foldr deleteBinding e is)
  where
    bs = e ^.. bindings
    paths = staticPath <$> bs
    new = newBinding (name :| rest) v
    inherited = \case
      NixInheritBinding _ _ keys -> Just name `elem` fmap (^? keyName) keys
      _ -> False

-- | Remove an attribute from a set or a @let@: the bindings that define it
-- or attributes inside it, including inherited ones. Like 'attr', this
-- follows the path into nested sets only.
removeAttr :: [Text] -> Expr -> Expr
removeAttr [] e = e
removeAttr path e = withoutInherited . snd . deleteItems defines $ e & bindings %~ inside
  where
    defines = maybe False (path `isPrefixOf`) . staticPath
    inside b = case staticPath b >>= (`stripPrefix` path) of
      Just rest@(_ : _) -> b & bindingValue . filtered isSet %~ removeAttr rest
      _ -> b
    withoutInherited = case path of
      [name] -> snd . deleteItems ((== Just name) . (^? keyName))
      _ -> id

-- | A binding @path = value;@.
newBinding :: NonEmpty Text -> Expr -> Binding
newBinding keys v =
  NixNormalBinding
    (AnnBinding (freshTok [Whitespace " "]) (freshTok []))
    (NixAttrPath freshAnn (NixStaticAttrKey freshAnn <$> keys))
    (v & leadingTrivia %~ \t -> if null t then [Whitespace " "] else t)

-- | The names in the attribute path of a binding that is not an @inherit@,
-- if none is interpolated.
staticPath :: Binding -> Maybe [Text]
staticPath = \case
  NixNormalBinding _ (NixAttrPath _ keys) _ -> traverse (^? keyName) (toList keys)
  NixInheritBinding {} -> Nothing

isSet :: NixExpr p -> Bool
isSet = \case
  NixSet {} -> True
  _ -> False

--------------------------------------------------------------------------------
-- Bindings

-- | The bindings of a set or of a @let@.
bindings :: Traversal' (NixExpr p) (NixBinding p)
bindings = bindingList . traverse

-- | The binding at the given position of a set or a @let@.
bindingAt :: Int -> Traversal' (NixExpr p) (NixBinding p)
bindingAt i = bindingList . ix i

bindingList :: Traversal' (NixExpr p) [NixBinding p]
bindingList f = \case
  NixSet a r bs -> NixSet a r <$> f bs
  NixLet a bs body -> (\bs' -> NixLet a bs' body) <$> f bs
  e -> pure e

-- | The value of a binding that is not an @inherit@.
bindingValue :: Traversal' (NixBinding p) (NixExpr p)
bindingValue f = \case
  NixNormalBinding a p e -> NixNormalBinding a p <$> f e
  b -> pure b

-- | The keys of a binding's attribute path, or the names it inherits.
bindingKeys :: Traversal' (NixBinding p) (NixAttrKey p)
bindingKeys f = \case
  NixNormalBinding a (NixAttrPath pa keys) e -> (\keys' -> NixNormalBinding a (NixAttrPath pa keys') e) <$> traverse f keys
  NixInheritBinding a s keys -> NixInheritBinding a s <$> traverse f keys

-- | The name of an attribute key that is not interpolated: @a@ or @"a"@.
-- Names that are not valid identifiers are printed quoted.
keyName :: Traversal' AttrKey Text
keyName f = \case
  NixStaticAttrKey a x -> NixStaticAttrKey a <$> f x
  NixDynamicStringAttrKey a [NixStringLiteral la x] -> (\x' -> NixDynamicStringAttrKey a [NixStringLiteral la x']) <$> f x
  NixDynamicStringAttrKey a [] -> (\x' -> NixDynamicStringAttrKey a [NixStringLiteral freshAnn x' | not (T.null x')]) <$> f ""
  k -> pure k

-- | The scope of @inherit (scope) ...;@.
inheritScope :: Traversal' (NixBinding p) (NixExpr p)
inheritScope f = \case
  NixInheritBinding a (Just s) keys -> (\s' -> NixInheritBinding a (Just s') keys) <$> f s
  b -> pure b

-- | Insert a binding into a set or a @let@ at the given position, laid out
-- like the bindings around it. A position past the end appends.
insertBinding :: (Pass p) => Int -> NixBinding p -> Expr -> Expr
insertBinding i (toPs -> b) = bindingItems %~ insertItem True i b

-- | Add a binding at the end of a set or a @let@.
appendBinding :: (Pass p) => NixBinding p -> Expr -> Expr
appendBinding = insertBinding maxBound

-- | Delete the binding at the given position of a set or a @let@, along with
-- the comments in front of it.
deleteBinding :: Int -> Expr -> Expr
deleteBinding i = bindingItems %~ deleteItem i

-- | Insert a name into an @inherit@ at the given position. A position past
-- the end appends.
insertInherited :: Int -> Text -> Binding -> Binding
insertInherited i name = inheritItems %~ insertItem False i (NixStaticAttrKey freshAnn name)

--------------------------------------------------------------------------------
-- Deleting anywhere

-- | What 'deleteWhere' deletes: the elements of lists ('Expr'), the
-- bindings of sets and @let@s ('Binding'), the names of @inherit@s
-- ('AttrKey') and the formal arguments of functions ('Formal').
class (ExactPrint a) => Item a where
  -- | Delete the items of an expression itself (not of its subexpressions)
  -- that satisfy a predicate, and tell whether there were any.
  deleteItems :: (a -> Bool) -> Expr -> (Any, Expr)

instance Item (NixExpr Ps) where
  deleteItems p = listItems (deleteAll p)

instance Item (NixBinding Ps) where
  deleteItems p = bindingItems (deleteAll p)

instance Item (NixAttrKey Ps) where
  -- An @inherit@ that would be left without names goes as a whole.
  deleteItems p e = deleteItems emptied e >>= traverseOf (bindings . inheritItems) (deleteAll p)
    where
      emptied :: Binding -> Bool
      emptied = \case
        NixInheritBinding _ _ keys@(_ : _) -> all p keys
        _ -> False

instance Item (NixFormal Ps) where
  deleteItems p = traverseOf lamPat $ \pat -> case findIndices p (pat ^.. formals) of
    [] -> pure pat
    -- From the last one, so that the positions of the others stay.
    is -> (Any True, foldr deleteFormal pat is)

-- | Delete the items that satisfy a predicate wherever they are, along with
-- the comments in front of them. 'Nothing' if there is no such item.
--
-- > -- Delete the formal arguments that are not used.
-- > deleteWhere @Formal (has (formalName . filtered (`notElem` used))) e
--
-- Several bindings can cover a cursor, those around it too; to delete only
-- the innermost one, compare spans, as in the example at the top.
deleteWhere :: (Item a) => (a -> Bool) -> Expr -> Maybe Expr
deleteWhere p e = case go e of
  (Any True, e') -> Just e'
  _ -> Nothing
  where
    go x = children go x >>= deleteItems p

-- | Delete the items that satisfy a predicate, from the last one.
deleteAll :: (ExactPrint a) => (a -> Bool) -> ([a], Tok) -> (Any, ([a], Tok))
deleteAll p items = case findIndices p (fst items) of
  [] -> (Any False, items)
  is -> (Any True, foldr deleteItem items is)

--------------------------------------------------------------------------------
-- Function arguments

-- | The formal arguments of a set pattern: @a@ and @b@ in @{ a, b ? 1 }:@.
formals :: Traversal' (NixFuncPat p) (NixFormal p)
formals f = \case
  NixSetPat a e as fs -> NixSetPat a e as <$> traverse f fs
  p -> pure p

-- | The name of a formal argument.
formalName :: Lens' (NixFormal p) Text
formalName f (NixFormal a x d) = (\x' -> NixFormal a x' d) <$> f x

-- | The default of a formal argument, if it has one.
formalDefault :: Traversal' (NixFormal p) (NixExpr p)
formalDefault f = \case
  NixFormal a x (Just d) -> NixFormal a x . Just <$> f d
  b -> pure b

-- | Insert a formal argument into a set pattern at the given position, laid
-- out like the arguments around it, whether commas come first or last on
-- their lines. A position past the end appends (before @...@, if there is
-- one).
insertFormal :: (Pass p) => Int -> NixFormal p -> FuncPat -> FuncPat
insertFormal i0 (toPs -> new) = \case
  NixSetPat a ellipses as fs ->
    let i = max 0 (min (length fs) i0)
        (before, after) = splitAt i fs
        hasEllipsis = ellipses == NixSetPatEllipsis
        ellipsisTok = fromMaybe (freshTok [Whitespace " "]) (setPatEllipsis a)
        isLast = null after && not hasEllipsis
        neighbours = reverse before <> after
        -- The layout of the nearest argument but the first, which may be
        -- on the line of the opening brace; or of the only one.
        model = listToMaybe (reverse (drop 1 before) <> (if null before then drop 1 after else after)) <|> listToMaybe fs
        nameTrivia = case model of
          Just f -> layoutLike [Whitespace " "] (f ^. leadingTrivia)
          Nothing
            | hasEllipsis -> layoutLike [Whitespace " "] (tokTrivia ellipsisTok)
            | hasNewline (tokTrivia (setPatClose a)) -> [Newline, Indent (closeIndent + 2)]
            | otherwise -> [Whitespace " "]
        closeIndent = fromMaybe 0 (indentOf (tokTrivia (setPatClose a)))
        -- Commas come first on their lines, or right after the arguments.
        commaTrivia = maybe [] (layoutLike [] . tokTrivia) (neighbours ^? traverse . comma . _Just)
        lastComma = fs ^? _last . comma . _Just
        -- Comments after the previous argument on its line stay there.
        (previousLine, after') = case after of
          next : rest
            | hasNewline nameTrivia,
              (sameLine, nextLines@(_ : _)) <- break (== Newline) (next ^. leadingTrivia) ->
                (sameLine, (next & leadingTrivia .~ carriageReturn sameLine <> nextLines) : rest)
          _ -> ([], after)
        new' = new & leadingTrivia .~ previousLine <> nameTrivia
        fs'
          -- The new argument is last: it takes the comma (or none) of the
          -- argument that was last, which now needs one.
          | isLast =
              (before & _last . comma ?~ fromMaybe (freshTok commaTrivia) lastComma)
                <> [new' & comma .~ (fresh <$> lastComma)]
          | otherwise = before <> [new' & comma ?~ freshTok commaTrivia] <> after'
        fresh c = freshTok (layoutLike [] (tokTrivia c))
        close = setPatClose a
        close'
          | null fs && not hasEllipsis && null (tokTrivia close) = close {tokTrivia = [Whitespace " "]}
          | otherwise = close
     in NixSetPat a {setPatClose = close'} ellipses as fs'
  p -> p
  where
    -- On a new line at the same indentation as the given trivia, if that
    -- has one, or else as given.
    layoutLike sameLine t
      | hasNewline t = [Newline, Indent (fromMaybe 0 (indentOf t))]
      | otherwise = sameLine

-- | Add a formal argument at the end of a set pattern (before @...@).
appendFormal :: (Pass p) => NixFormal p -> FuncPat -> FuncPat
appendFormal = insertFormal maxBound

-- | Delete the formal argument at the given position of a set pattern,
-- along with the comments in front of it.
deleteFormal :: Int -> FuncPat -> FuncPat
deleteFormal i = \case
  NixSetPat a ellipses as fs
    | (_, deleted : _) <- splitAt i fs,
      i >= 0 ->
        let hasEllipsis = ellipses == NixSetPatEllipsis
            -- What follows the arguments: the ellipsis or the closing brace.
            next = if hasEllipsis then fromMaybe (freshTok [Whitespace " "]) (setPatEllipsis a) else setPatClose a
            (fs', next') = deleteItem i (fs, next)
            a'
              | hasEllipsis = a {setPatEllipsis = Just next'}
              | otherwise = a {setPatClose = next'}
            -- Without a trailing comma, the argument that is now last loses
            -- its comma.
            fs''
              | not hasEllipsis,
                null (drop (i + 1) fs),
                Nothing <- deleted ^. comma =
                  fs' & _last . comma .~ Nothing
              | otherwise = fs'
         in NixSetPat a' ellipses as fs''
  p -> p

-- | The comma after a formal argument.
comma :: Lens' Formal (Maybe Tok)
comma f (NixFormal fa x d) = (\c -> NixFormal fa {formalComma = c} x d) <$> f (formalComma fa)

indentOf :: Trivia -> Maybe Int
indentOf t = listToMaybe [n | Indent n <- reverse t]

--------------------------------------------------------------------------------
-- Lists

-- | The elements of a list.
elements :: Traversal' (NixExpr p) (NixExpr p)
elements = elementList . traverse

-- | The element at the given position of a list.
elementAt :: Int -> Traversal' (NixExpr p) (NixExpr p)
elementAt i = elementList . ix i

elementList :: Traversal' (NixExpr p) [NixExpr p]
elementList f = \case
  NixList a xs -> NixList a <$> f xs
  e -> pure e

-- | Insert an element into a list at the given position, laid out like the
-- elements around it. A position past the end appends.
insertElement :: (Pass p) => Int -> NixExpr p -> Expr -> Expr
insertElement i (toPs -> x) = listItems %~ insertItem True i x

-- | Add an element at the end of a list.
appendElement :: (Pass p) => NixExpr p -> Expr -> Expr
appendElement = insertElement maxBound

-- | Delete the element at the given position of a list, along with the
-- comments in front of it.
deleteElement :: Int -> Expr -> Expr
deleteElement i = listItems %~ deleteItem i

--------------------------------------------------------------------------------
-- Layout of items between delimiters
--
-- The items of a list, a set, a @let@ or an @inherit@ are each preceded by
-- their trivia, and the closing token by the trivia after the last item.
-- Comments on the line where an item ends belong to that item, even though
-- they are part of the trivia of the next token.

-- | The elements of a list, and the closing bracket.
listItems :: Traversal' Expr ([Expr], Tok)
listItems f = \case
  NixList a xs -> (\(xs', c) -> NixList a {listClose = c} xs') <$> f (xs, listClose a)
  e -> pure e

-- | The bindings of a set or a @let@, and the closing brace or the @in@.
bindingItems :: Traversal' Expr ([Binding], Tok)
bindingItems f = \case
  NixSet a r bs -> (\(bs', c) -> NixSet a {setClose = c} r bs') <$> f (bs, setClose a)
  NixLet a bs body -> (\(bs', c) -> NixLet a {inTok = c} bs' body) <$> f (bs, inTok a)
  e -> pure e

-- | The names of an @inherit@, and the semicolon.
inheritItems :: Traversal' Binding ([AttrKey], Tok)
inheritItems f = \case
  NixInheritBinding a s keys -> (\(keys', c) -> NixInheritBinding a {inheritSemicolon = c} s keys') <$> f (keys, inheritSemicolon a)
  b -> pure b

-- | Insert an item, laying it out like its neighbours. With padding, an item
-- inserted into an empty container on one line is surrounded by spaces.
insertItem :: (ExactPrint a) => Bool -> Int -> a -> ([a], Tok) -> ([a], Tok)
insertItem pad i0 x (items, close) = case rest of
  next : rest' -> (before <> [x'] <> ((next & leadingTrivia %~ nextTrivia) : rest'), close)
  [] -> (before <> [x'], close {tokTrivia = closeTrivia})
  where
    i = max 0 (min (length items) i0)
    (before, rest) = splitAt i items
    -- The trivia following the insertion point, split at the end of the line.
    following = maybe (tokTrivia close) (^. leadingTrivia) (listToMaybe rest)
    (sameLine, nextLines) = break (== Newline) following
    multiline = not (null nextLines)
    x' = x & leadingTrivia .~ newTrivia
    newTrivia
      | multiline = sameLine <> [Newline, Indent itemIndent]
      | otherwise = [Whitespace " "]
    -- The new item's line ends like the line before it.
    nextTrivia t
      | multiline = carriageReturn sameLine <> nextLines
      | otherwise = t
    closeTrivia
      | multiline = carriageReturn sameLine <> nextLines
      | pad && null (tokTrivia close) = [Whitespace " "]
      | otherwise = tokTrivia close
    -- The indentation of items: that of a neighbour, or one level deeper
    -- than the closing token.
    itemIndent = case [n | Just n <- indentOf . (^. leadingTrivia) <$> (take 1 rest <> reverse before)] of
      n : _ -> n
      [] -> fromMaybe 0 (indentOf (tokTrivia close)) + 2

-- | Delete an item, with the comments in front of it and those after it on
-- its line.
deleteItem :: (ExactPrint a) => Int -> ([a], Tok) -> ([a], Tok)
deleteItem i (items, close) = case splitAt i items of
  (before, x : rest) | i >= 0 -> case rest of
    next : rest' -> (before <> ((next & leadingTrivia %~ joined) : rest'), close)
    [] -> (before, close {tokTrivia = joinedClose (tokTrivia close)})
    where
      deleted = x ^. leadingTrivia
      onNewLine = hasNewline deleted
      -- The comments after the previous item on its line, which are in front
      -- of the deleted item if that starts a line.
      previousLine
        | onNewLine = trimEnd (takeWhile (/= Newline) deleted)
        | otherwise = []
      -- Keep the comments after the previous item, and the lines in front of
      -- the next token; drop the deleted item's own comments.
      joined following
        | hasNewline following =
            previousLine
              <> (if onNewLine then [] else carriageReturn (takeWhile (/= Newline) following))
              <> dropWhile (/= Newline) following
        -- The next item was on the deleted item's line, and takes its place.
        | onNewLine = previousLine <> lastLineStart <> dropWhile isWhitespace following
        | otherwise = following
      -- A comment to the end of the line before a closing token on the same
      -- line needs a line break.
      joinedClose following
        | hasNewline following = joined following
        | any isLineComment previousLine = previousLine <> [Newline, Indent 0]
        | otherwise = previousLine <> following
      lastLineStart = Newline : filter isIndentation (reverse (takeWhile (/= Newline) (reverse deleted)))
      isIndentation = \case
        Indent _ -> True
        Whitespace _ -> True
        _ -> False
      isWhitespace = \case
        Whitespace _ -> True
        _ -> False
      isLineComment = \case
        LineComment _ -> True
        _ -> False
      -- Without the spaces at the end, but with the carriage return of a CRLF
      -- line ending.
      trimEnd t = case reverse t of
        Whitespace w : before' -> trimEnd (reverse before') <> carriageReturn [Whitespace w]
        _ -> t
  _ -> (items, close)

-- | The carriage return at the end of the text of a line, if it ends with
-- CRLF.
carriageReturn :: Trivia -> Trivia
carriageReturn t = case reverse t of
  Whitespace w : _ | "\r" `T.isSuffixOf` w -> [Whitespace "\r"]
  _ -> []

--------------------------------------------------------------------------------
-- Literals

-- | Literals.
literal :: Traversal' (NixExpr p) NixLiteral
literal f = \case
  NixLit a l -> NixLit a <$> f l
  e -> pure e

-- | Integer literals.
int :: Traversal' (NixExpr p) Integer
int f = \case
  NixLit a (NixInteger n) -> NixLit a . NixInteger <$> f n
  e -> pure e

-- | @true@ and @false@.
bool :: Traversal' (NixExpr p) Bool
bool f = \case
  NixLit a (NixBoolean b) -> NixLit a . NixBoolean <$> f b
  e -> pure e

-- | The text of strings without interpolation.
string :: Traversal' Expr Text
string f = \case
  NixString a k parts
    | Just t <- literalText parts -> NixString a k . replaceText parts <$> f t
  e -> pure e
  where
    literalText = fmap T.concat . traverse (\case NixStringLiteral _ t -> Just t; _ -> Nothing)
    -- Keep the token and spelling of a single part, so that unchanged text
    -- is printed as written.
    replaceText parts t = case parts of
      [NixStringLiteral a _] | not (T.null t) -> [NixStringLiteral a t]
      _ -> [NixStringLiteral freshAnn t | not (T.null t)]

--------------------------------------------------------------------------------
-- Subexpressions

-- | The expression of a file.
root :: Lens' File Expr
root f (File e trailing) = (`File` trailing) <$> f e

-- | The argument pattern of a lambda.
lamPat :: Traversal' (NixExpr p) (NixFuncPat p)
lamPat f = \case
  NixLam a p body -> (\p' -> NixLam a p' body) <$> f p
  e -> pure e

-- | The body of a lambda.
lamBody :: Traversal' (NixExpr p) (NixExpr p)
lamBody f = \case
  NixLam a p body -> NixLam a p <$> f body
  e -> pure e

-- | The body of a @let@.
letBody :: Traversal' (NixExpr p) (NixExpr p)
letBody f = \case
  NixLet a bs body -> NixLet a bs <$> f body
  e -> pure e

-- | The function of an application. For @f x y@, this is @f x@.
appFunction :: Traversal' (NixExpr p) (NixExpr p)
appFunction f = \case
  NixApp a g x -> (\g' -> NixApp a g' x) <$> f g
  e -> pure e

-- | The argument of an application. For @f x y@, this is @y@.
appArgument :: Traversal' (NixExpr p) (NixExpr p)
appArgument f = \case
  NixApp a g x -> NixApp a g <$> f x
  e -> pure e

-- | The condition of an @if@.
ifCondition :: Traversal' (NixExpr p) (NixExpr p)
ifCondition f = \case
  NixIf a c t e -> (\c' -> NixIf a c' t e) <$> f c
  e -> pure e

-- | The @then@ branch of an @if@.
ifThen :: Traversal' (NixExpr p) (NixExpr p)
ifThen f = \case
  NixIf a c t e -> (\t' -> NixIf a c t' e) <$> f t
  e -> pure e

-- | The @else@ branch of an @if@.
ifElse :: Traversal' (NixExpr p) (NixExpr p)
ifElse f = \case
  NixIf a c t e -> NixIf a c t <$> f e
  e -> pure e

-- | The scope of a @with@: @lib@ in @with lib; e@.
withScope :: Traversal' (NixExpr p) (NixExpr p)
withScope f = \case
  NixWith a s body -> (\s' -> NixWith a s' body) <$> f s
  e -> pure e

-- | The body of a @with@: @e@ in @with lib; e@.
withBody :: Traversal' (NixExpr p) (NixExpr p)
withBody f = \case
  NixWith a s body -> NixWith a s <$> f body
  e -> pure e

-- | The condition of an @assert@.
assertCondition :: Traversal' (NixExpr p) (NixExpr p)
assertCondition f = \case
  NixAssert a c body -> (\c' -> NixAssert a c' body) <$> f c
  e -> pure e

-- | The body of an @assert@, after the semicolon.
assertBody :: Traversal' (NixExpr p) (NixExpr p)
assertBody f = \case
  NixAssert a c body -> NixAssert a c <$> f body
  e -> pure e

-- | The expression of a selection. For @e.a.b@, this is @e@.
selectSubject :: Traversal' (NixExpr p) (NixExpr p)
selectSubject f = \case
  NixSelect a e p d -> (\e' -> NixSelect a e' p d) <$> f e
  e -> pure e

-- | The default of a selection, if it has one. For @e.a or d@, this is @d@.
selectDefault :: Traversal' (NixExpr p) (NixExpr p)
selectDefault f = \case
  NixSelect a e p (Just d) -> NixSelect a e p . Just <$> f d
  e -> pure e

-- | The expression inside parentheses.
parenthesized :: Traversal' (NixExpr p) (NixExpr p)
parenthesized f = \case
  NixPar a e -> NixPar a <$> f e
  e -> pure e

