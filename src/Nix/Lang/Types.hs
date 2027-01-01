{-# LANGUAGE UndecidableInstances #-}

-- | The Nix syntax tree.
--
-- The tree is shared by two passes, in the spirit of
-- <https://gitlab.haskell.org/ghc/ghc/-/wikis/implementing-trees-that-grow Trees that Grow>:
--
-- * 'Nix.Lang.Types.Ps.Ps', produced by the parser, where every node carries
--   the tokens needed to print it back exactly ("Nix.Lang.Annotation").
-- * 'Nix.Lang.Types.Syn.Syn', for trees built by hand, where nodes carry
--   nothing.
--
-- Every constructor's first field is an annotation of type @'XAnn' p a@, where
-- @a@ is the parsed-pass annotation for that node (for instance t'AnnSet' for
-- sets). A pass chooses what to store by giving an instance of 'XAnn'.
module Nix.Lang.Types
  ( -- * Passes
    XAnn,
    ForallAnn,
    Reannotate,
    reannotate,
    reannotateBinding,

    -- * Expressions
    NixExpr (..),
    NixLiteral (..),
    BinaryOp (..),
    NixSetIsRecursive (..),

    -- * Strings and paths
    NixStringKind (..),
    NixStringPart (..),

    -- * Attributes and bindings
    NixAttrKey (..),
    NixAttrPath (..),
    NixBinding (..),

    -- * Function arguments
    NixFuncPat (..),
    NixFormal (..),
    NixSetPatAs (..),
    NixSetPatAsLocation (..),
    NixSetPatHasEllipsis (..),

    -- * Subexpressions
    HasChildren (..),
  )
where

import Data.Data (Data)
import Data.Kind (Constraint, Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Lens.Micro (Traversal')
import Nix.Lang.Annotation

--------------------------------------------------------------------------------

-- | The annotation stored by pass @p@ in nodes whose parsed annotation type is
-- @a@.
type family XAnn p a

-- | @c@ holds for every annotation of pass @p@.
type ForallAnn (c :: Type -> Constraint) p =
  ( c (XAnn p AnnVar),
    c (XAnn p AnnLit),
    c (XAnn p AnnPar),
    c (XAnn p AnnString),
    c (XAnn p AnnStringLiteral),
    c (XAnn p AnnInterpol),
    c (XAnn p AnnPath),
    c (XAnn p AnnEnvPath),
    c (XAnn p AnnLam),
    c (XAnn p AnnApp),
    c (XAnn p AnnBinApp),
    c (XAnn p AnnUnary),
    c (XAnn p AnnList),
    c (XAnn p AnnSet),
    c (XAnn p AnnLet),
    c (XAnn p AnnHasAttr),
    c (XAnn p AnnSelect),
    c (XAnn p AnnIf),
    c (XAnn p AnnWith),
    c (XAnn p AnnAssert),
    c (XAnn p AnnStaticKey),
    c (XAnn p AnnAttrPath),
    c (XAnn p AnnBinding),
    c (XAnn p AnnInherit),
    c (XAnn p AnnVarPat),
    c (XAnn p AnnSetPat),
    c (XAnn p AnnSetPatAs),
    c (XAnn p AnnFormal)
  )

--------------------------------------------------------------------------------

-- | A Nix expression, in pass @p@.
data NixExpr p
  = -- | @x@
    NixVar (XAnn p AnnVar) Text
  | -- | @1@, @2.5@, @true@, @null@, @https://nixos.org@
    NixLit (XAnn p AnnLit) NixLiteral
  | -- | @(e)@
    NixPar (XAnn p AnnPar) (NixExpr p)
  | -- | @"a ${b} c"@ or @''a ${b} c''@
    NixString (XAnn p AnnString) NixStringKind [NixStringPart p]
  | -- | @./a/b@, @~/a@, @/a/${b}/c@
    --
    -- The parts of a path are its literal text and its interpolations; a path
    -- without interpolation is a single literal part.
    NixPath (XAnn p AnnPath) [NixStringPart p]
  | -- | @<nixpkgs/lib>@, holding the text between the angle brackets.
    NixEnvPath (XAnn p AnnEnvPath) Text
  | -- | @pat: e@
    NixLam (XAnn p AnnLam) (NixFuncPat p) (NixExpr p)
  | -- | @f x@
    NixApp (XAnn p AnnApp) (NixExpr p) (NixExpr p)
  | -- | @a + b@, @a // b@, ...
    NixBinApp (XAnn p AnnBinApp) BinaryOp (NixExpr p) (NixExpr p)
  | -- | @!e@
    NixNotApp (XAnn p AnnUnary) (NixExpr p)
  | -- | @-e@
    NixNegApp (XAnn p AnnUnary) (NixExpr p)
  | -- | @[ a b c ]@
    NixList (XAnn p AnnList) [NixExpr p]
  | -- | @{ a = 1; }@ or @rec { a = 1; }@
    NixSet (XAnn p AnnSet) NixSetIsRecursive [NixBinding p]
  | -- | @let a = 1; in e@
    NixLet (XAnn p AnnLet) [NixBinding p] (NixExpr p)
  | -- | @e ? a.b@
    NixHasAttr (XAnn p AnnHasAttr) (NixExpr p) (NixAttrPath p)
  | -- | @e.a.b@ or @e.a.b or d@
    NixSelect (XAnn p AnnSelect) (NixExpr p) (NixAttrPath p) (Maybe (NixExpr p))
  | -- | @if c then a else b@
    NixIf (XAnn p AnnIf) (NixExpr p) (NixExpr p) (NixExpr p)
  | -- | @with e; body@
    NixWith (XAnn p AnnWith) (NixExpr p) (NixExpr p)
  | -- | @assert e; body@
    NixAssert (XAnn p AnnAssert) (NixExpr p) (NixExpr p)

-- | A literal.
data NixLiteral
  = NixInteger Integer
  | NixFloat Double
  | NixBoolean Bool
  | NixNull
  | -- | An unquoted URI, such as @https://nixos.org@.
    NixUri Text
  deriving (Show, Eq, Data)

-- | A binary operator.
data BinaryOp
  = -- | @++@
    OpConcat
  | -- | @*@
    OpMul
  | -- | @/@
    OpDiv
  | -- | @+@
    OpAdd
  | -- | @-@
    OpSub
  | -- | @//@
    OpUpdate
  | -- | @<@
    OpLT
  | -- | @<=@
    OpLE
  | -- | @>@
    OpGT
  | -- | @>=@
    OpGE
  | -- | @==@
    OpEq
  | -- | @!=@
    OpNEq
  | -- | @&&@
    OpAnd
  | -- | @||@
    OpOr
  | -- | @->@
    OpImpl
  | -- | @|>@, as in @x |> f@. Nix only allows this and @<|@ with the
    -- experimental feature @pipe-operators@.
    OpPipeInto
  | -- | @<|@, as in @f <| x@.
    OpPipeFrom
  deriving (Show, Eq, Ord, Enum, Bounded, Data)

-- | Whether a set is @rec@.
data NixSetIsRecursive
  = -- | @rec { ... }@
    NixSetRecursive
  | -- | @{ ... }@
    NixSetNonRecursive
  deriving (Show, Eq, Ord, Data)

--------------------------------------------------------------------------------

-- | The kind of a string.
data NixStringKind
  = -- | @"..."@
    NixDoubleQuoted
  | -- | @\'\'...\'\'@
    --
    -- The text of an indented string is kept as written: common indentation
    -- is not stripped.
    --
    -- An escaped line break (@\'\'\\n@) is decoded like a real one. Nix
    -- does not count it when stripping indentation, so such a string can
    -- change its value if it is printed from scratch (after
    -- 'Nix.Lang.Types.Ps.toSyn'). Parsed strings are printed as written.
    NixIndented
  deriving (Show, Eq, Ord, Data)

-- | A part of a string, of a path, or of a quoted attribute name.
data NixStringPart p
  = -- | Literal text, with escape sequences decoded. The line endings of a
    -- double-quoted string are line feeds, whatever they are in the source.
    NixStringLiteral (XAnn p AnnStringLiteral) Text
  | -- | @${e}@
    NixStringInterpol (XAnn p AnnInterpol) (NixExpr p)

--------------------------------------------------------------------------------

-- | An attribute name.
data NixAttrKey p
  = -- | @a@
    NixStaticAttrKey (XAnn p AnnStaticKey) Text
  | -- | @"a${b}"@
    NixDynamicStringAttrKey (XAnn p AnnString) [NixStringPart p]
  | -- | @${e}@
    NixDynamicInterpolAttrKey (XAnn p AnnInterpol) (NixExpr p)

-- | @a.b."c".${d}@
data NixAttrPath p = NixAttrPath (XAnn p AnnAttrPath) (NonEmpty (NixAttrKey p))

-- | A binding of a set or of a @let@.
data NixBinding p
  = -- | @a.b = e;@
    NixNormalBinding (XAnn p AnnBinding) (NixAttrPath p) (NixExpr p)
  | -- | @inherit a b;@ or @inherit (e) a b;@
    NixInheritBinding (XAnn p AnnInherit) (Maybe (NixExpr p)) [NixAttrKey p]

--------------------------------------------------------------------------------

-- | The argument of a function.
data NixFuncPat p
  = -- | @x: ...@
    NixVarPat (XAnn p AnnVarPat) Text
  | -- | @args\@{ a, b ? c, ... }: ...@
    NixSetPat (XAnn p AnnSetPat) NixSetPatHasEllipsis (Maybe (NixSetPatAs p)) [NixFormal p]

-- | A formal argument: @a@ or @a ? default@.
data NixFormal p = NixFormal (XAnn p AnnFormal) Text (Maybe (NixExpr p))

-- | The @args\@@ part of a set pattern.
data NixSetPatAs p = NixSetPatAs (XAnn p AnnSetPatAs) NixSetPatAsLocation Text

-- | Where the name of a set pattern is.
data NixSetPatAsLocation
  = -- | @args\@{ ... }@
    NixSetPatAsLeading
  | -- | @{ ... }\@args@
    NixSetPatAsTrailing
  deriving (Show, Eq, Ord, Data)

-- | Whether a set pattern accepts other attributes (@...@).
data NixSetPatHasEllipsis
  = -- | @{ a, ... }@
    NixSetPatEllipsis
  | -- | @{ a }@
    NixSetPatNoEllipsis
  deriving (Show, Eq, Ord, Data)

--------------------------------------------------------------------------------
-- Changing passes

-- | A conversion of each annotation from pass @p@ to pass @q@. The proxy
-- tells which node annotation is converted.
type Reannotate p q = forall a. (FreshAnn a) => Proxy a -> XAnn p a -> XAnn q a

-- | Convert a tree from one pass to another.
--
-- For instance, 'Nix.Lang.Types.Ps.toSyn' is @reannotate (\_ _ -> ())@.
reannotate :: Reannotate p q -> NixExpr p -> NixExpr q
reannotate f = expr
  where
    expr = \case
      NixVar a x -> NixVar (f (Proxy @AnnVar) a) x
      NixLit a l -> NixLit (f (Proxy @AnnLit) a) l
      NixPar a e -> NixPar (f (Proxy @AnnPar) a) (expr e)
      NixString a k parts -> NixString (f (Proxy @AnnString) a) k (stringPart <$> parts)
      NixPath a parts -> NixPath (f (Proxy @AnnPath) a) (stringPart <$> parts)
      NixEnvPath a p -> NixEnvPath (f (Proxy @AnnEnvPath) a) p
      NixLam a pat body -> NixLam (f (Proxy @AnnLam) a) (funcPat pat) (expr body)
      NixApp a g x -> NixApp (f (Proxy @AnnApp) a) (expr g) (expr x)
      NixBinApp a op l r -> NixBinApp (f (Proxy @AnnBinApp) a) op (expr l) (expr r)
      NixNotApp a e -> NixNotApp (f (Proxy @AnnUnary) a) (expr e)
      NixNegApp a e -> NixNegApp (f (Proxy @AnnUnary) a) (expr e)
      NixList a xs -> NixList (f (Proxy @AnnList) a) (expr <$> xs)
      NixSet a r bs -> NixSet (f (Proxy @AnnSet) a) r (reannotateBinding f <$> bs)
      NixLet a bs body -> NixLet (f (Proxy @AnnLet) a) (reannotateBinding f <$> bs) (expr body)
      NixHasAttr a e p -> NixHasAttr (f (Proxy @AnnHasAttr) a) (expr e) (reannotateAttrPath f p)
      NixSelect a e p d -> NixSelect (f (Proxy @AnnSelect) a) (expr e) (reannotateAttrPath f p) (expr <$> d)
      NixIf a c t e -> NixIf (f (Proxy @AnnIf) a) (expr c) (expr t) (expr e)
      NixWith a s body -> NixWith (f (Proxy @AnnWith) a) (expr s) (expr body)
      NixAssert a c body -> NixAssert (f (Proxy @AnnAssert) a) (expr c) (expr body)
    stringPart = reannotateStringPart f
    funcPat = \case
      NixVarPat a x -> NixVarPat (f (Proxy @AnnVarPat) a) x
      NixSetPat a ell as formals ->
        NixSetPat
          (f (Proxy @AnnSetPat) a)
          ell
          ((\(NixSetPatAs a' loc x) -> NixSetPatAs (f (Proxy @AnnSetPatAs) a') loc x) <$> as)
          ((\(NixFormal a' x d) -> NixFormal (f (Proxy @AnnFormal) a') x (expr <$> d)) <$> formals)

reannotateStringPart :: Reannotate p q -> NixStringPart p -> NixStringPart q
reannotateStringPart f = \case
  NixStringLiteral a t -> NixStringLiteral (f (Proxy @AnnStringLiteral) a) t
  NixStringInterpol a e -> NixStringInterpol (f (Proxy @AnnInterpol) a) (reannotate f e)

reannotateAttrKey :: Reannotate p q -> NixAttrKey p -> NixAttrKey q
reannotateAttrKey f = \case
  NixStaticAttrKey a x -> NixStaticAttrKey (f (Proxy @AnnStaticKey) a) x
  NixDynamicStringAttrKey a parts -> NixDynamicStringAttrKey (f (Proxy @AnnString) a) (reannotateStringPart f <$> parts)
  NixDynamicInterpolAttrKey a e -> NixDynamicInterpolAttrKey (f (Proxy @AnnInterpol) a) (reannotate f e)

reannotateAttrPath :: Reannotate p q -> NixAttrPath p -> NixAttrPath q
reannotateAttrPath f (NixAttrPath a keys) = NixAttrPath (f (Proxy @AnnAttrPath) a) (reannotateAttrKey f <$> keys)

-- | 'reannotate' for bindings.
reannotateBinding :: Reannotate p q -> NixBinding p -> NixBinding q
reannotateBinding f = \case
  NixNormalBinding a p e -> NixNormalBinding (f (Proxy @AnnBinding) a) (reannotateAttrPath f p) (reannotate f e)
  NixInheritBinding a s keys -> NixInheritBinding (f (Proxy @AnnInherit) a) (reannotate f <$> s) (reannotateAttrKey f <$> keys)

--------------------------------------------------------------------------------
-- Subexpressions

-- | Syntax with expressions inside it.
class HasChildren f where
  -- | The expressions directly inside, in source order: the operands of an
  -- expression, the values of bindings, interpolations and the defaults of
  -- formal arguments.
  --
  -- With "Lens.Micro", @'Lens.Micro.cosmosOf' children@ reaches an
  -- expression and every expression inside it, and
  -- @'Lens.Micro.transformOf' children f@ rewrites every expression with
  -- @f@, from the leaves up:
  --
  -- > -- The variables used in an expression.
  -- > variables :: NixExpr p -> [Text]
  -- > variables e = [x | NixVar _ x <- toListOf (cosmosOf children) e]
  children :: Traversal' (f p) (NixExpr p)

instance HasChildren NixExpr where
  children f = \case
    NixPar a e -> NixPar a <$> f e
    NixString a k parts -> NixString a k <$> traverse (children f) parts
    NixPath a parts -> NixPath a <$> traverse (children f) parts
    NixLam a p body -> NixLam a <$> children f p <*> f body
    NixApp a g x -> NixApp a <$> f g <*> f x
    NixBinApp a op l r -> NixBinApp a op <$> f l <*> f r
    NixNotApp a e -> NixNotApp a <$> f e
    NixNegApp a e -> NixNegApp a <$> f e
    NixList a xs -> NixList a <$> traverse f xs
    NixSet a r bs -> NixSet a r <$> traverse (children f) bs
    NixLet a bs body -> NixLet a <$> traverse (children f) bs <*> f body
    NixHasAttr a e p -> NixHasAttr a <$> f e <*> children f p
    NixSelect a e p d -> NixSelect a <$> f e <*> children f p <*> traverse f d
    NixIf a c t e -> NixIf a <$> f c <*> f t <*> f e
    NixWith a s body -> NixWith a <$> f s <*> f body
    NixAssert a c body -> NixAssert a <$> f c <*> f body
    e -> pure e

instance HasChildren NixStringPart where
  children f = \case
    NixStringInterpol a e -> NixStringInterpol a <$> f e
    p -> pure p

instance HasChildren NixAttrKey where
  children f = \case
    NixDynamicStringAttrKey a parts -> NixDynamicStringAttrKey a <$> traverse (children f) parts
    NixDynamicInterpolAttrKey a e -> NixDynamicInterpolAttrKey a <$> f e
    k -> pure k

instance HasChildren NixAttrPath where
  children f (NixAttrPath a keys) = NixAttrPath a <$> traverse (children f) keys

instance HasChildren NixBinding where
  children f = \case
    NixNormalBinding a p e -> NixNormalBinding a <$> children f p <*> f e
    NixInheritBinding a s keys -> NixInheritBinding a <$> traverse f s <*> traverse (children f) keys

instance HasChildren NixFuncPat where
  children f = \case
    NixSetPat a ell as formals -> NixSetPat a ell as <$> traverse (children f) formals
    p -> pure p

instance HasChildren NixFormal where
  children f (NixFormal a x d) = NixFormal a x <$> traverse f d

--------------------------------------------------------------------------------

deriving instance (ForallAnn Show p) => Show (NixExpr p)

deriving instance (ForallAnn Show p) => Show (NixStringPart p)

deriving instance (ForallAnn Show p) => Show (NixAttrKey p)

deriving instance (ForallAnn Show p) => Show (NixAttrPath p)

deriving instance (ForallAnn Show p) => Show (NixBinding p)

deriving instance (ForallAnn Show p) => Show (NixFuncPat p)

deriving instance (ForallAnn Show p) => Show (NixFormal p)

deriving instance (ForallAnn Show p) => Show (NixSetPatAs p)

deriving instance (ForallAnn Eq p) => Eq (NixExpr p)

deriving instance (ForallAnn Eq p) => Eq (NixStringPart p)

deriving instance (ForallAnn Eq p) => Eq (NixAttrKey p)

deriving instance (ForallAnn Eq p) => Eq (NixAttrPath p)

deriving instance (ForallAnn Eq p) => Eq (NixBinding p)

deriving instance (ForallAnn Eq p) => Eq (NixFuncPat p)

deriving instance (ForallAnn Eq p) => Eq (NixFormal p)

deriving instance (ForallAnn Eq p) => Eq (NixSetPatAs p)

deriving instance (Data p, ForallAnn Data p) => Data (NixExpr p)

deriving instance (Data p, ForallAnn Data p) => Data (NixStringPart p)

deriving instance (Data p, ForallAnn Data p) => Data (NixAttrKey p)

deriving instance (Data p, ForallAnn Data p) => Data (NixAttrPath p)

deriving instance (Data p, ForallAnn Data p) => Data (NixBinding p)

deriving instance (Data p, ForallAnn Data p) => Data (NixFuncPat p)

deriving instance (Data p, ForallAnn Data p) => Data (NixFormal p)

deriving instance (Data p, ForallAnn Data p) => Data (NixSetPatAs p)
