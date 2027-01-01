-- | The parsed pass: trees produced by "Nix.Lang.Parser", annotated with the
-- tokens and trivia ("Nix.Lang.Annotation") needed to print them back exactly
-- with "Nix.Lang.ExactPrint" and to edit them with "Nix.Lang.Edit".
--
-- To build Nix syntax from scratch, use "Nix.Lang.Types.Syn" instead.
module Nix.Lang.Types.Ps
  ( Ps,
    File (..),
    Expr,
    StringPart,
    AttrKey,
    AttrPath,
    Binding,
    FuncPat,
    Formal,
    SetPatAs,
    toSyn,
    toSynBinding,
  )
where

import Data.Data (Data)
import Nix.Lang.Annotation (Trivia)
import Nix.Lang.Types
import Nix.Lang.Types.Syn (Syn)

-- | The parsed pass. Its annotations are the "Nix.Lang.Annotation" records.
data Ps
  deriving (Data)

type instance XAnn Ps a = a

-- | A whole Nix file.
data File = File
  { fileExpr :: Expr,
    -- | Whitespace and comments after the expression.
    fileTrailingTrivia :: Trivia
  }
  deriving (Show, Eq, Data)

type Expr = NixExpr Ps

type StringPart = NixStringPart Ps

type AttrKey = NixAttrKey Ps

type AttrPath = NixAttrPath Ps

type Binding = NixBinding Ps

type FuncPat = NixFuncPat Ps

type Formal = NixFormal Ps

type SetPatAs = NixSetPatAs Ps

-- | Forget the annotations of a parsed tree.
toSyn :: NixExpr Ps -> NixExpr Syn
toSyn = reannotate (\_ _ -> ())

-- | Forget the annotations of a parsed binding.
toSynBinding :: NixBinding Ps -> NixBinding Syn
toSynBinding = reannotateBinding (\_ _ -> ())
