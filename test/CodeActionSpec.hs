-- | Code actions, as a language server would offer them, written with the
-- editing API: each takes the range under the cursor and a parsed file, and
-- gives the edited file, or 'Nothing' if it does not apply there. They are
-- checked through the text edits a server would send.
module CodeActionSpec (tests) where

import Control.Monad (guard)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import Lens.Micro (anyOf, filtered, has, toListOf, traverseOf, (^..), (^?))
import Nix.Lang.Annotation (AnnPar (..), Tok (..), isComment)
import Nix.Lang.Edit
import Nix.Lang.ExactPrint (addParens, exactPrint, sourceSpan)
import Nix.Lang.Parser (parseErrorMessage, parseFile)
import Nix.Lang.TextEdit
import Nix.Lang.Types
import Nix.Lang.Types.Ps
import qualified Nix.Lang.Types.Syn as Syn
import Test.Tasty
import Test.Tasty.HUnit
import Util

tests :: TestTree
tests =
  testGroup
    "code actions"
    [ testGroup "add a missing argument" (actionCases addArgument addArgumentCases),
      testGroup "delete a binding" (actionCases removeBinding removeBindingCases),
      testGroup "remove an argument" (actionCases removeArgument removeArgumentCases),
      testGroup "convert to inherit" (actionCases toInherit toInheritCases),
      testGroup "remove parentheses" (actionCases removeParens removeParensCases),
      testCase "a converted binding covers nothing" $ do
        let f = parsedFile "{\n  a = 1;\n  b = b;\n}"
        fmap (toListOf (enclosing @Binding (Range 4 4))) (toInherit (Range 13 13) f)
          @?= Just (toListOf (enclosing @Binding (Range 4 4)) f)
    ]

--------------------------------------------------------------------------------
-- The actions

type CodeAction = Range -> File -> Maybe File

-- | On a variable in a function with an argument set, add the variable to
-- the set.
addArgument :: CodeAction
addArgument r file = do
  NixVar _ name <- file ^? enclosing @Expr r
  let add pat = do
        guard (name `notElem` pat ^.. formals . formalName)
        pure (appendFormal (Syn.mkFormal name Nothing) pat)
  attempt (enclosingWhere hasArgumentSet r . lamPat) add file
  where
    hasArgumentSet :: Expr -> Bool
    hasArgumentSet = \case
      NixLam _ NixSetPat {} _ -> True
      _ -> False

addArgumentCases :: [(Text, Maybe Text)]
addArgumentCases =
  [ ("{ lib, stdenv }:\nstdenv.mkDerivation { buildInputs = [ ¦foo ]; }", Just "{ lib, stdenv, foo }:\nstdenv.mkDerivation { buildInputs = [ foo ]; }"),
    ("{\n  lib,\n  stdenv,\n}:\n[ fo¦o ]", Just "{\n  lib,\n  stdenv,\n  foo,\n}:\n[ foo ]"),
    ("{\n  lib,\n  stdenv\n}:\n[ foo¦ ]", Just "{\n  lib,\n  stdenv,\n  foo\n}:\n[ foo ]"),
    ("{ lib\n, stdenv\n}:\n[ foo¦ ]", Just "{ lib\n, stdenv\n, foo\n}:\n[ foo ]"),
    ("{ lib, ... }:\nfoo¦", Just "{ lib, foo, ... }:\nfoo"),
    ("{\n  lib,\n  ...\n}:\nfoo¦", Just "{\n  lib,\n  foo,\n  ...\n}:\nfoo"),
    ("{\n  lib, # the library\n  stdenv\n}:\nfoo¦", Just "{\n  lib, # the library\n  stdenv,\n  foo\n}:\nfoo"),
    ("{ }:\nfoo¦", Just "{ foo }:\nfoo"),
    ("{ lib }:\nx: { a = foo¦; }", Just "{ lib, foo }:\nx: { a = foo; }"),
    ("{ foo }:\nfoo¦", Nothing),
    ("x: foo¦", Nothing),
    ("{ lib }: [ 1¦ ]", Nothing)
  ]

-- | Delete the binding whose name is under the cursor (or an @inherit@). A
-- @let@ left without bindings is replaced by its body.
--
-- The cursor must be on the name: anywhere else in a binding, it may be in
-- the indentation in front of a binding inside it.
removeBinding :: CodeAction
removeBinding r file = do
  binding <- file ^? enclosing @Binding r
  guard (anyOf bindingKeys (covers r) binding)
  target <- sourceSpan binding
  -- The cursor may be in several bindings: delete the innermost one, which
  -- is the one with its span.
  file' <- traverseOf root (deleteWhere @Binding ((== Just target) . sourceSpan)) file
  pure (modify (enclosingWhere isEmptyLet r) letBodyOf file')
  where
    isEmptyLet :: Expr -> Bool
    isEmptyLet = \case
      NixLet _ [] _ -> True
      _ -> False
    letBodyOf = \case
      NixLet _ _ body -> body
      e -> e

removeBindingCases :: [(Text, Maybe Text)]
removeBindingCases =
  [ ("{\n  a = 1;\n  b¦ = 2;\n  c = 3;\n}", Just "{\n  a = 1;\n  c = 3;\n}"),
    ("{\n  a = 1;\n  # about b\n  b¦ = 2;\n}", Just "{\n  a = 1;\n}"),
    ("{ «a» = 1; b = 2; }", Just "{ b = 2; }"),
    ("{\n  a = {\n ¦   b = 1;\n  };\n}", Nothing),
    ("{\n  a¦ = {\n    b = 1;\n  };\n  c = 2;\n}", Just "{\n  c = 2;\n}"),
    ("{ a = 1¦; }", Nothing),
    ("{\n  a = 1; # about a\n  b¦ = 2; # about b\n}", Just "{\n  a = 1; # about a\n}"),
    ("{ a = 1; b¦ = 2; }", Just "{ a = 1; }"),
    ("{ a = { b¦ = 1; c = 2; }; }", Just "{ a = { c = 2; }; }"),
    ("{ inherit a¦ b; c = 1; }", Just "{ c = 1; }"),
    ("let\n  a¦ = 1;\nin\nb", Just "b"),
    ("x: let a¦ = 1; in x", Just "x: x"),
    ("[ 1¦ ]", Nothing)
  ]

-- | Delete the formal argument under the cursor.
removeArgument :: CodeAction
removeArgument r file = do
  target <- sourceSpan =<< file ^? enclosing @Formal r
  traverseOf root (deleteWhere @Formal ((== Just target) . sourceSpan)) file

removeArgumentCases :: [(Text, Maybe Text)]
removeArgumentCases =
  [ ("{ lib, st¦denv }:\nlib", Just "{ lib }:\nlib"),
    ("{ li¦b, stdenv }:\nstdenv", Just "{ stdenv }:\nstdenv"),
    ("{\n  lib,\n  std¦env,\n}:\nlib", Just "{\n  lib,\n}:\nlib"),
    ("{\n  lib,\n  std¦env\n}:\nlib", Just "{\n  lib\n}:\nlib"),
    ("{\n  li¦b,\n  stdenv,\n}:\nstdenv", Just "{\n  stdenv,\n}:\nstdenv"),
    ("{\n  lib,\n  # the compiler\n  std¦env,\n  fetchurl,\n}:\nlib", Just "{\n  lib,\n  fetchurl,\n}:\nlib"),
    ("{ lib\n, std¦env\n, fetchurl\n}:\nlib", Just "{ lib\n, fetchurl\n}:\nlib"),
    ("{ lib\n, fetch¦url\n}:\nlib", Just "{ lib\n}:\nlib"),
    ("{ lib, std¦env, ... }:\nlib", Just "{ lib, ... }:\nlib"),
    ("{\n  lib,\n  std¦env,\n  ...\n}:\nlib", Just "{\n  lib,\n  ...\n}:\nlib"),
    ("{ lib, x ? ¦1 }:\nlib", Just "{ lib }:\nlib"),
    ("{ lib }:\nli¦b", Nothing)
  ]

-- | Turn @x = x;@ into @inherit x;@, and @x = a.x;@ into
-- @inherit (a) x;@.
toInherit :: CodeAction
toInherit r = attempt (enclosingWhere (has (bindings . filtered (covers r))) r) $ \container ->
  attempt (bindings . filtered (covers r)) (convert (isPlainSet container)) container
  where
    isPlainSet :: Expr -> Bool
    isPlainSet = \case
      NixSet _ NixSetNonRecursive _ -> True
      _ -> False
    convert plain = \case
      NixNormalBinding _ (NixAttrPath _ (key :| [])) value -> do
        name <- key ^? keyName
        case value of
          -- In a @let@ or a @rec@ set, @x = x@ refers to itself.
          NixVar _ x | x == name, plain -> Just (fromSyn (Syn.mkInherit [name]))
          -- The scope is moved from the file, with its comments.
          NixSelect _ scope (NixAttrPath _ (key' :| [])) Nothing
            | key' ^? keyName == Just name ->
                Just (replace inheritScope (unparenthesized scope) (fromSyn (Syn.mkInheritFrom (Syn.mkVar "scope") [name])))
          _ -> Nothing
      _ -> Nothing
    unparenthesized = \case
      NixPar _ e -> unparenthesized e
      e -> e

toInheritCases :: [(Text, Maybe Text)]
toInheritCases =
  [ ("{\n  inherit lib;\n  pa¦ckage = package;\n}", Just "{\n  inherit lib;\n  inherit package;\n}"),
    ("{ ver¦sion = old.version; }", Just "{ inherit (old) version; }"),
    ("let\n  src¦ = (fetch { }).src;\nin\nsrc", Just "let\n  inherit (fetch { }) src;\nin\nsrc"),
    ("{ a = { b¦ = c.b; }; }", Just "{ a = { inherit (c) b; }; }"),
    ("rec { x¦ = x; }", Nothing),
    ("let x¦ = x; in x", Nothing),
    ("{ a¦ = b; }", Nothing),
    ("{ a.b¦ = a; }", Nothing),
    ("{ x¦ = a.x or 1; }", Nothing)
  ]

-- | Remove the parentheses around the cursor, where they are not needed.
removeParens :: CodeAction
removeParens r file = do
  file' <- attempt (enclosingWhere isParens r) unwrap file
  -- Printing adds back parentheses that are needed.
  guard (addParens file' == file')
  pure file'
  where
    isParens :: Expr -> Bool
    isParens = \case
      NixPar {} -> True
      _ -> False
    unwrap = \case
      -- Comments in front of the closing parenthesis would be lost.
      NixPar a e | not (any isComment (tokTrivia (parClose a))) -> Just e
      _ -> Nothing

removeParensCases :: [(Text, Maybe Text)]
removeParensCases =
  [ ("f (x¦)", Just "f x"),
    ("{ a = (f x¦); }", Just "{ a = f x; }"),
    ("{ a = «(f x)»; }", Just "{ a = f x; }"),
    ("( ¦1 )", Just "1"),
    ("x: (y: y¦)", Just "x: y: y"),
    ("(a + b¦) * c", Nothing),
    ("[ (f¦ x) ]", Nothing),
    ("f (\n  x # comment\n¦)", Nothing),
    ("f x¦", Nothing)
  ]

--------------------------------------------------------------------------------
-- Running actions

-- | Each case is source with the cursor marked by ¦ (or a selection between
-- « and »), and the expected result.
actionCases :: CodeAction -> [(Text, Maybe Text)] -> [TestTree]
actionCases action = fmap $ \(marked, expected) -> testCase (show marked) $ do
  let (source, range) = unmark marked
  file <- either (assertFailure . parseErrorMessage) pure (parseFile "<test>" source)
  case action range file of
    Nothing -> Nothing @?= expected
    Just file' -> do
      let edits = textEdits file file'
          result = applyTextEdits edits source
      result @?= exactPrint file'
      Just result @?= expected

unmark :: Text -> (Text, Range)
unmark marked = case T.breakOn "¦" marked of
  (before, rest)
    | not (T.null rest) -> (before <> T.drop 1 rest, Range (T.length before) (T.length before))
  _ ->
    let (before, rest) = T.breakOn "«" marked
        (inside, rest') = T.breakOn "»" (T.drop 1 rest)
     in (before <> inside <> T.drop 1 rest', Range (T.length before) (T.length before + T.length inside))
