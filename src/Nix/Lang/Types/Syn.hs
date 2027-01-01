-- | The syntactic pass: annotation-free trees for building Nix code by hand.
--
-- Such trees are rendered with "Nix.Lang.RFCPrint", and can be spliced into a
-- parsed file with 'Nix.Lang.Edit.fromSyn'.
--
-- > import Nix.Lang.RFCPrint (formatExpr)
-- > import Nix.Lang.Types.Syn
-- >
-- > example :: Expr
-- > example = mkLet [mkBinding "x" (mkInt 1)] (mkBinApp OpAdd (mkVar "x") (mkInt 2))
-- >
-- > -- formatExpr example == "let\n  x = 1;\nin\nx + 2"
module Nix.Lang.Types.Syn
  ( Syn,
    Expr,
    StringPart,
    AttrKey,
    AttrPath,
    Binding,
    FuncPat,
    Formal,
    SetPatAs,

    -- * Expressions
    mkVar,
    mkLit,
    mkInt,
    mkFloat,
    mkBool,
    mkTrue,
    mkFalse,
    mkNull,
    mkUri,
    mkPar,
    mkLam,
    mkApp,
    mkBinApp,
    mkNot,
    mkNeg,
    mkList,
    mkSet,
    mkRecSet,
    mkLet,
    mkHasAttr,
    mkSelect,
    mkSelectOr,
    mkVarPath,
    mkIf,
    mkWith,
    mkAssert,

    -- * Strings and paths
    mkText,
    mkIndentedText,
    mkString,
    mkIndentedString,
    mkStringLiteral,
    mkInterpol,
    mkPath,
    mkInterpolatedPath,
    mkEnvPath,

    -- * Attributes and bindings
    mkAttr,
    mkQuotedAttr,
    mkStringAttr,
    mkInterpolAttr,
    mkAttrPath,
    mkAttrs,
    mkBinding,
    mkNormalBinding,
    mkInherit,
    mkInheritFrom,

    -- * Function arguments
    mkVarPat,
    mkSetPat,
    mkFormals,
    mkFormal,
    mkSetPatAs,

    -- * Re-exports
    module Nix.Lang.Types,
  )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Lang.Types

-- | The syntactic pass. Its annotations are all @()@.
data Syn
  deriving (Data)

type instance XAnn Syn a = ()

type Expr = NixExpr Syn

type StringPart = NixStringPart Syn

type AttrKey = NixAttrKey Syn

type AttrPath = NixAttrPath Syn

type Binding = NixBinding Syn

type FuncPat = NixFuncPat Syn

type Formal = NixFormal Syn

type SetPatAs = NixSetPatAs Syn

--------------------------------------------------------------------------------
-- Expressions

mkVar :: Text -> Expr
mkVar = NixVar ()

mkLit :: NixLiteral -> Expr
mkLit = NixLit ()

mkInt :: Integer -> Expr
mkInt = mkLit . NixInteger

mkFloat :: Double -> Expr
mkFloat = mkLit . NixFloat

mkBool :: Bool -> Expr
mkBool = mkLit . NixBoolean

mkTrue :: Expr
mkTrue = mkBool True

mkFalse :: Expr
mkFalse = mkBool False

mkNull :: Expr
mkNull = mkLit NixNull

mkUri :: Text -> Expr
mkUri = mkLit . NixUri

mkPar :: Expr -> Expr
mkPar = NixPar ()

mkLam :: FuncPat -> Expr -> Expr
mkLam = NixLam ()

mkApp :: Expr -> Expr -> Expr
mkApp = NixApp ()

mkBinApp :: BinaryOp -> Expr -> Expr -> Expr
mkBinApp = NixBinApp ()

mkNot :: Expr -> Expr
mkNot = NixNotApp ()

mkNeg :: Expr -> Expr
mkNeg = NixNegApp ()

mkList :: [Expr] -> Expr
mkList = NixList ()

mkSet :: [Binding] -> Expr
mkSet = NixSet () NixSetNonRecursive

mkRecSet :: [Binding] -> Expr
mkRecSet = NixSet () NixSetRecursive

mkLet :: [Binding] -> Expr -> Expr
mkLet = NixLet ()

mkHasAttr :: Expr -> AttrPath -> Expr
mkHasAttr = NixHasAttr ()

mkSelect :: Expr -> AttrPath -> Expr
mkSelect e path = NixSelect () e path Nothing

-- | A variable and the attributes selected from it, such as
-- @dockerTools.pullImage@ from @mkVarPath "dockerTools" ["pullImage"]@.
-- Names are quoted when printed if they need to be, as in @lib."2.0"@.
mkVarPath :: Text -> [Text] -> Expr
mkVarPath x = \case
  [] -> mkVar x
  n : ns -> mkSelect (mkVar x) (mkAttrs (n :| ns))

-- | @e.path or fallback@
mkSelectOr :: Expr -> AttrPath -> Expr -> Expr
mkSelectOr e path fallback = NixSelect () e path (Just fallback)

mkIf :: Expr -> Expr -> Expr -> Expr
mkIf = NixIf ()

mkWith :: Expr -> Expr -> Expr
mkWith = NixWith ()

mkAssert :: Expr -> Expr -> Expr
mkAssert = NixAssert ()

--------------------------------------------------------------------------------
-- Strings and paths

-- | A double-quoted string with the given contents. Quotes, backslashes and
-- @${@ are escaped when printed, so the value of the string is the text.
mkText :: Text -> Expr
mkText t = mkString [mkStringLiteral t | not (T.null t)]

-- | An indented string with the given contents.
mkIndentedText :: Text -> Expr
mkIndentedText t = mkIndentedString [mkStringLiteral t | not (T.null t)]

-- | A double-quoted string.
mkString :: [StringPart] -> Expr
mkString = NixString () NixDoubleQuoted

-- | An indented (@\'\'...\'\'@) string.
mkIndentedString :: [StringPart] -> Expr
mkIndentedString = NixString () NixIndented

mkStringLiteral :: Text -> StringPart
mkStringLiteral = NixStringLiteral ()

mkInterpol :: Expr -> StringPart
mkInterpol = NixStringInterpol ()

-- | A path without interpolation, such as @./foo/bar.nix@.
mkPath :: Text -> Expr
mkPath p = mkInterpolatedPath [mkStringLiteral p]

mkInterpolatedPath :: [StringPart] -> Expr
mkInterpolatedPath = NixPath ()

-- | @<p>@
mkEnvPath :: Text -> Expr
mkEnvPath = NixEnvPath ()

--------------------------------------------------------------------------------
-- Attributes and bindings

-- | An attribute name, printed in quotes if it is not an identifier or is a
-- keyword, as in @"if"@ or @"Cargo.lock"@.
mkAttr :: Text -> AttrKey
mkAttr = NixStaticAttrKey ()

-- | An attribute name in quotes, even if it does not need them, as in
-- @"foo"@. 'mkAttr' quotes only the names that need it.
mkQuotedAttr :: Text -> AttrKey
mkQuotedAttr t = mkStringAttr [mkStringLiteral t | not (T.null t)]

-- | A quoted attribute name with interpolations, such as @"${a}-b"@.
mkStringAttr :: [StringPart] -> AttrKey
mkStringAttr = NixDynamicStringAttrKey ()

-- | @${e}@
mkInterpolAttr :: Expr -> AttrKey
mkInterpolAttr = NixDynamicInterpolAttrKey ()

mkAttrPath :: NonEmpty AttrKey -> AttrPath
mkAttrPath = NixAttrPath ()

-- | An attribute path of plain names.
mkAttrs :: NonEmpty Text -> AttrPath
mkAttrs = mkAttrPath . fmap mkAttr

-- | @name = e;@, with the name quoted if it needs to be (see 'mkAttr').
mkBinding :: Text -> Expr -> Binding
mkBinding name = mkNormalBinding (mkAttrs (pure name))

-- | @path = e;@
mkNormalBinding :: AttrPath -> Expr -> Binding
mkNormalBinding = NixNormalBinding ()

-- | @inherit a b;@
mkInherit :: [Text] -> Binding
mkInherit = NixInheritBinding () Nothing . fmap mkAttr

-- | @inherit (scope) a b;@
mkInheritFrom :: Expr -> [Text] -> Binding
mkInheritFrom scope = NixInheritBinding () (Just scope) . fmap mkAttr

--------------------------------------------------------------------------------
-- Function arguments

mkVarPat :: Text -> FuncPat
mkVarPat = NixVarPat ()

mkSetPat :: NixSetPatHasEllipsis -> Maybe SetPatAs -> [Formal] -> FuncPat
mkSetPat = NixSetPat ()

-- | A formal argument, with an optional default.
mkFormal :: Text -> Maybe Expr -> Formal
mkFormal = NixFormal ()

-- | An argument set of names without defaults, such as @{ lib, stdenv }@,
-- for 'mkLam'.
mkFormals :: [Text] -> FuncPat
mkFormals names = mkSetPat NixSetPatNoEllipsis Nothing [mkFormal n Nothing | n <- names]

mkSetPatAs :: NixSetPatAsLocation -> Text -> SetPatAs
mkSetPatAs = NixSetPatAs ()
