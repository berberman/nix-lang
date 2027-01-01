-- | The annotations of parsed ('Nix.Lang.Types.Ps.Ps') trees.
--
-- Every token of the source (a keyword, a delimiter, an identifier, a run of
-- string text) is a t'Tok', which holds the /trivia/ in front of it: the
-- whitespace and comments since the previous token. The indentation of a
-- line is stored relative to the node around it ('Indent'), so that code
-- follows its surroundings when it is moved; "Nix.Lang.ExactPrint" explains
-- how.
module Nix.Lang.Annotation
  ( -- * Source locations
    SrcLoc (..),
    SrcSpan (..),
    startLoc,
    advanceLoc,

    -- * Trivia
    Trivia,
    TriviaItem (..),
    isComment,
    hasNewline,

    -- * Tokens
    Tok (..),
    freshTok,

    -- * Node annotations
    FreshAnn (..),
    AnnVar (..),
    AnnLit (..),
    AnnPar (..),
    AnnString (..),
    AnnStringLiteral (..),
    AnnInterpol (..),
    AnnPath (..),
    AnnEnvPath (..),
    AnnLam (..),
    AnnApp (..),
    AnnBinApp (..),
    AnnUnary (..),
    AnnList (..),
    AnnSet (..),
    AnnLet (..),
    AnnHasAttr (..),
    AnnSelect (..),
    AnnIf (..),
    AnnWith (..),
    AnnAssert (..),
    AnnStaticKey (..),
    AnnAttrPath (..),
    AnnBinding (..),
    AnnInherit (..),
    AnnVarPat (..),
    AnnSetPat (..),
    AnnSetPatAs (..),
    AnnFormal (..),
  )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Text qualified as T

--------------------------------------------------------------------------------
-- Source locations

-- | A position in the source text.
data SrcLoc = SrcLoc
  { -- | Offset in characters from the start of the input, starting at 0.
    locOffset :: !Int,
    -- | Line number, starting at 1.
    locLine :: !Int,
    -- | Column number, starting at 1.
    locColumn :: !Int
  }
  deriving (Show, Eq, Ord, Data)

-- | A half-open range of source text.
data SrcSpan = SrcSpan
  { spanStart :: !SrcLoc,
    spanEnd :: !SrcLoc
  }
  deriving (Show, Eq, Ord, Data)

-- | The start of a text.
startLoc :: SrcLoc
startLoc = SrcLoc 0 1 1

-- | The location after some text, which starts at the given location.
advanceLoc :: SrcLoc -> Text -> SrcLoc
advanceLoc = T.foldl' $ \(SrcLoc o l c) -> \case
  '\n' -> SrcLoc (o + 1) (l + 1) 1
  _ -> SrcLoc (o + 1) l (c + 1)

--------------------------------------------------------------------------------
-- Trivia

-- | The whitespace and comments between two tokens.
type Trivia = [TriviaItem]

-- | A piece of trivia.
data TriviaItem
  = -- | Whitespace that does not break the line (spaces, tabs, carriage
    -- returns), stored verbatim.
    Whitespace !Text
  | -- | A line feed.
    Newline
  | -- | The indentation (number of leading spaces) of a line that contains a
    -- token or a comment, relative to the indentation of the line on which
    -- the innermost enclosing syntax node starts; in front of the first token
    -- of a node, that is the node around it. It always directly follows a
    -- 'Newline'. Blank lines have no 'Indent'.
    Indent !Int
  | -- | A line comment: the text after @#@ up to the end of the line.
    LineComment !Text
  | -- | A block comment: the text between @/*@ and @*/@.
    BlockComment !Text
  deriving (Show, Eq, Data)

-- | Whether a piece of trivia is a comment.
isComment :: TriviaItem -> Bool
isComment = \case
  LineComment _ -> True
  BlockComment _ -> True
  _ -> False

-- | Whether some trivia contains a line break.
hasNewline :: Trivia -> Bool
hasNewline = any (== Newline)

--------------------------------------------------------------------------------
-- Tokens

-- | A concrete token in parsed source.
--
-- The token text itself is not stored here: it is determined by the syntax
-- node owning the token (a keyword, an identifier from the tree, ...).
data Tok = Tok
  { -- | Whitespace and comments before the token.
    tokTrivia :: !Trivia,
    -- | Where the token was parsed from. Tokens made by edits have no span.
    tokSpan :: !(Maybe SrcSpan)
  }
  deriving (Show, Eq, Data)

-- | A token not coming from any source, preceded by the given trivia.
freshTok :: Trivia -> Tok
freshTok trivia = Tok trivia Nothing

--------------------------------------------------------------------------------
-- Node annotations
--
-- One record per syntax node, holding the tokens the node owns directly.
-- Children are not included: they carry their own annotations.
--
-- The tree is always the source of truth: if a node lacks a token it needs
-- (for example an @or@ keyword after a default was added to a selection), the
-- exact printer makes one up, and superfluous tokens are ignored.

-- | @x@
newtype AnnVar = AnnVar {varTok :: Tok}
  deriving (Show, Eq, Data)

-- | Literals keep their source text so that spellings such as @1.50@ or
-- @007@ survive a round trip.
data AnnLit = AnnLit
  { litTok :: !Tok,
    litSource :: !Text
  }
  deriving (Show, Eq, Data)

-- | @( e )@
data AnnPar = AnnPar
  { parOpen :: !Tok,
    parClose :: !Tok
  }
  deriving (Show, Eq, Data)

-- | Delimiters of a string, or of a quoted attribute name: @"@ or @''@.
data AnnString = AnnString
  { stringOpen :: !Tok,
    stringClose :: !Tok
  }
  deriving (Show, Eq, Data)

-- | A run of literal text in a string or a path, with its source spelling
-- (escape sequences included).
data AnnStringLiteral = AnnStringLiteral
  { stringLiteralTok :: !Tok,
    stringLiteralSource :: !Text
  }
  deriving (Show, Eq, Data)

-- | @${ e }@
data AnnInterpol = AnnInterpol
  { interpolOpen :: !Tok,
    interpolClose :: !Tok
  }
  deriving (Show, Eq, Data)

-- | Paths own no tokens besides their parts.
data AnnPath = AnnPath
  deriving (Show, Eq, Data)

-- | @<nixpkgs>@, as a single token.
newtype AnnEnvPath = AnnEnvPath {envPathTok :: Tok}
  deriving (Show, Eq, Data)

-- | The colon of a lambda.
newtype AnnLam = AnnLam {lamColon :: Tok}
  deriving (Show, Eq, Data)

-- | Function application owns no tokens.
data AnnApp = AnnApp
  deriving (Show, Eq, Data)

-- | The operator of a binary operation.
newtype AnnBinApp = AnnBinApp {binOpTok :: Tok}
  deriving (Show, Eq, Data)

-- | The operator of @!e@ or @-e@.
newtype AnnUnary = AnnUnary {unaryOpTok :: Tok}
  deriving (Show, Eq, Data)

-- | @[ ... ]@
data AnnList = AnnList
  { listOpen :: !Tok,
    listClose :: !Tok
  }
  deriving (Show, Eq, Data)

-- | @rec { ... }@
data AnnSet = AnnSet
  { recTok :: !(Maybe Tok),
    setOpen :: !Tok,
    setClose :: !Tok
  }
  deriving (Show, Eq, Data)

-- | @let ... in@
data AnnLet = AnnLet
  { letTok :: !Tok,
    inTok :: !Tok
  }
  deriving (Show, Eq, Data)

-- | The @?@ of @e ? a.b@.
newtype AnnHasAttr = AnnHasAttr {hasAttrQuestion :: Tok}
  deriving (Show, Eq, Data)

-- | The @.@ of @e.a.b@ and the @or@ of an optional default.
data AnnSelect = AnnSelect
  { selectDot :: !Tok,
    selectOr :: !(Maybe Tok)
  }
  deriving (Show, Eq, Data)

-- | @if ... then ... else@
data AnnIf = AnnIf
  { ifTok :: !Tok,
    thenTok :: !Tok,
    elseTok :: !Tok
  }
  deriving (Show, Eq, Data)

-- | @with ...;@
data AnnWith = AnnWith
  { withTok :: !Tok,
    withSemicolon :: !Tok
  }
  deriving (Show, Eq, Data)

-- | @assert ...;@
data AnnAssert = AnnAssert
  { assertTok :: !Tok,
    assertSemicolon :: !Tok
  }
  deriving (Show, Eq, Data)

-- | A plain attribute name.
newtype AnnStaticKey = AnnStaticKey {staticKeyTok :: Tok}
  deriving (Show, Eq, Data)

-- | The dots between the keys of an attribute path (one fewer than keys).
newtype AnnAttrPath = AnnAttrPath {attrPathDots :: [Tok]}
  deriving (Show, Eq, Data)

-- | @= ... ;@
data AnnBinding = AnnBinding
  { bindingEq :: !Tok,
    bindingSemicolon :: !Tok
  }
  deriving (Show, Eq, Data)

-- | @inherit (...) ... ;@
data AnnInherit = AnnInherit
  { inheritTok :: !Tok,
    -- | Parentheses around the scope, if any.
    inheritParens :: !(Maybe (Tok, Tok)),
    inheritSemicolon :: !Tok
  }
  deriving (Show, Eq, Data)

-- | The name of @x: ...@.
newtype AnnVarPat = AnnVarPat {varPatTok :: Tok}
  deriving (Show, Eq, Data)

-- | @{ ..., ... }@
data AnnSetPat = AnnSetPat
  { setPatOpen :: !Tok,
    setPatClose :: !Tok,
    setPatEllipsis :: !(Maybe Tok)
  }
  deriving (Show, Eq, Data)

-- | @args\@@ or @\@args@.
data AnnSetPatAs = AnnSetPatAs
  { setPatAsName :: !Tok,
    setPatAsAt :: !Tok
  }
  deriving (Show, Eq, Data)

-- | A formal argument of a set pattern: its name, the @?@ before its default,
-- and the comma following it.
data AnnFormal = AnnFormal
  { formalNameTok :: !Tok,
    formalQuestion :: !(Maybe Tok),
    formalComma :: !(Maybe Tok)
  }
  deriving (Show, Eq, Data)

--------------------------------------------------------------------------------
-- Fresh annotations

-- | The annotation of a node made from scratch: fresh tokens without
-- trivia, and no source spellings. Optional tokens are left out; the exact
-- printer makes them up where they are needed.
class FreshAnn a where
  freshAnn :: a

instance FreshAnn AnnVar where freshAnn = AnnVar (freshTok [])

instance FreshAnn AnnLit where freshAnn = AnnLit (freshTok []) ""

instance FreshAnn AnnPar where freshAnn = AnnPar (freshTok []) (freshTok [])

instance FreshAnn AnnString where freshAnn = AnnString (freshTok []) (freshTok [])

instance FreshAnn AnnStringLiteral where freshAnn = AnnStringLiteral (freshTok []) ""

instance FreshAnn AnnInterpol where freshAnn = AnnInterpol (freshTok []) (freshTok [])

instance FreshAnn AnnPath where freshAnn = AnnPath

instance FreshAnn AnnEnvPath where freshAnn = AnnEnvPath (freshTok [])

instance FreshAnn AnnLam where freshAnn = AnnLam (freshTok [])

instance FreshAnn AnnApp where freshAnn = AnnApp

instance FreshAnn AnnBinApp where freshAnn = AnnBinApp (freshTok [])

instance FreshAnn AnnUnary where freshAnn = AnnUnary (freshTok [])

instance FreshAnn AnnList where freshAnn = AnnList (freshTok []) (freshTok [])

instance FreshAnn AnnSet where freshAnn = AnnSet Nothing (freshTok []) (freshTok [])

instance FreshAnn AnnLet where freshAnn = AnnLet (freshTok []) (freshTok [])

instance FreshAnn AnnHasAttr where freshAnn = AnnHasAttr (freshTok [])

instance FreshAnn AnnSelect where freshAnn = AnnSelect (freshTok []) Nothing

instance FreshAnn AnnIf where freshAnn = AnnIf (freshTok []) (freshTok []) (freshTok [])

instance FreshAnn AnnWith where freshAnn = AnnWith (freshTok []) (freshTok [])

instance FreshAnn AnnAssert where freshAnn = AnnAssert (freshTok []) (freshTok [])

instance FreshAnn AnnStaticKey where freshAnn = AnnStaticKey (freshTok [])

instance FreshAnn AnnAttrPath where freshAnn = AnnAttrPath []

instance FreshAnn AnnBinding where freshAnn = AnnBinding (freshTok []) (freshTok [])

instance FreshAnn AnnInherit where freshAnn = AnnInherit (freshTok []) Nothing (freshTok [])

instance FreshAnn AnnVarPat where freshAnn = AnnVarPat (freshTok [])

instance FreshAnn AnnSetPat where freshAnn = AnnSetPat (freshTok []) (freshTok []) Nothing

instance FreshAnn AnnSetPatAs where freshAnn = AnnSetPatAs (freshTok []) (freshTok [])

instance FreshAnn AnnFormal where freshAnn = AnnFormal (freshTok []) Nothing Nothing
