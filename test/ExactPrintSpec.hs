module ExactPrintSpec (tests) where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text.IO as T
import Lens.Micro (Traversal', filtered, has, over, set, toListOf, _2, _3, (&), (.~), (^.), (^..))
import Nix.Lang.Annotation
import Nix.Lang.Edit
import Nix.Lang.ExactPrint
import Nix.Lang.Parser
import Nix.Lang.Types
import Nix.Lang.Types.Ps
import Nix.Lang.Types.Syn (mkApp, mkInt, mkList, mkSet, mkVar)
import qualified Nix.Lang.Types.Syn as Syn
import qualified ParserSpec
import Test.Tasty
import Test.Tasty.HUnit
import Util

tests :: TestTree
tests =
  testGroup
    "exact print"
    [ testGroup "round trip" (roundTrips <$> snippets),
      testGroup "parser examples round trip" (roundTrips <$> ParserSpec.examples),
      testGroup "code without trivia" withoutTrivia,
      testCase "sample file round trips" $ T.readFile "test/sample.nix" >>= assertRoundTrip "test/sample.nix",
      nixpkgsRoundTrips,
      testGroup "trivia" triviaTests,
      testGroup "edited trees" editedTrees
    ]

assertRoundTrip :: FilePath -> Text -> Assertion
assertRoundTrip file input = case parseFile file input of
  Left err -> assertFailure (parseErrorMessage err)
  Right x -> exactPrint x @?= input

roundTrips :: Text -> TestTree
roundTrips input = testCase (show input) (assertRoundTrip "<test>" input)

snippets :: [Text]
snippets =
  [ "\"a$${b}c\"",
    "[\n  a\n  b\n]",
    "{\n  x = 1;\n  y = 2;\n}",
    "let\n  x = 1;\nin\n  x",
    "if\n  a\nthen\n  b\nelse\n  c",
    "with\n  l\n;\n  1",
    "assert\n  a == 1\n;\n  2",
    "a\n?\n  b",
    "a.b.c\nor\n  d.e",
    "let\n  # comment f\n  f =\n    x:\n    # comment y\n    y:\n    x;\nin f",
    "{ comment_no_ws = [a/**/]; }",
    "a.b.${c}.\"d\".\"${\"e\"}\"",
    "''\n  a ''${b}\n    '''c''\\n\n''",
    "./a/${b}/c${d}",
    "1.0e3 + 0.5 + 00.10",
    "\"\\u\\${\"",
    "\r\n{\r\n  a = 1;\r\n}\r\n",
    "\t{\n\ta = 1; # tab\n}",
    "/* leading */ 1 /* trailing */\n\n# end\n",
    "x:\n\n\ny",
    "1",
    "1\n",
    "!-1",
    "1 .a",
    "./x .a",
    "x: .5 + 1. + 01.5",
    "[ /a//b/${c}///d -b/c ]",
    -- Layouts that code formatted with nixfmt, such as nixpkgs, does not have.
    "/*\n  a \n\tb\t\n*/\n# c \n{ \n  d = 1;\t\n}  \n",
    "[\n/*\n*/\n      /*\n   a\n  */ 1\n /* b\n  * c\n      */\n]",
    "''\n      a ''\\t ''\\\n  ''$b $''\\n '''\n\t c\n    ''",
    "''  a\n b $''",
    "\n\n\"${\n\n  f\n\n    x\n}\"",
    "\"${/* a */\"${ b }\"/* c */}\"",
    "{\n  inherit # a\n    b\n    # c\n      d\n  ;\n  inherit (e) # f\n    g /* h */;\n}"
  ]

nixpkgsRoundTrips :: TestTree
nixpkgsRoundTrips = nixpkgsTest "nixpkgs round trips (if found)" id $ \f input -> case parseFile f input of
  Left err -> Just ("does not parse\n" <> parseErrorMessage err)
  Right x
    | exactPrint x /= input -> Just "does not round trip"
    | otherwise -> Nothing

-- | Code with no whitespace or comments at all prints as code that reads
-- back as the same tree: tokens that would run together are separated, and
-- the parentheses that are needed are added.
withoutTrivia :: [TestTree]
withoutTrivia =
  [ testCase "parser examples" $ mapM_ (assertSame . parsed) ParserSpec.examples,
    testCase "sample file" $ T.readFile "test/sample.nix" >>= assertSame . fileExpr . parsedFile,
    testCase "every kind of expression in every position" $ mapM_ (assertSame . fromSyn) combinations,
    testCase "string parts next to each other" $ sequence_ [assertSameText kind [p, q] | kind <- [NixDoubleQuoted, NixIndented], p <- stringParts, q <- stringParts],
    testCase "edited strings with parts from the source" $
      sequence_
        [ assertSameText kind (parts <> [q])
        | (kind, parts) <- sourceStrings,
          q <- stringParts <> concat [parts' | (kind', parts') <- sourceStrings, kind' == kind]
        ]
  ]
  where
    assertSame e = do
      let printed = exactPrint (stripTrivia e)
      case parseExpr printed of
        Left err -> assertFailure (show printed <> " does not parse:\n" <> parseErrorMessage err)
        Right e' -> assertBool (show printed <> " reads back as " <> show (toSyn e')) (sameCode (toSyn e') (toSyn e))
    -- Strings are compared by their text, since literals next to each other
    -- are read back as one.
    assertSameText kind parts = do
      let e = NixString freshAnn kind parts
          printed = exactPrint e
      case parseExpr printed of
        Right (NixString _ kind' parts') | kind' == kind -> textOf parts' @?= textOf parts
        _ -> assertFailure (show printed <> " is not a string")
    textOf = coalesce . fmap (\case NixStringLiteral _ t -> Left t; NixStringInterpol _ x -> Right (toSyn x))
    coalesce = \case
      Left a : Left b : rest -> coalesce (Left (a <> b) : rest)
      Left "" : rest -> coalesce rest
      x : rest -> x : coalesce rest
      [] -> []
    literalPart = NixStringLiteral freshAnn
    stringParts = NixStringInterpol freshAnn (fromSyn (mkVar "x")) : fmap literalPart ["$", "{", "'", "''", "\\", "a", "${", "$$", "''$"]
    -- Strings whose last literal is spelled with a @$@, a @'@ or a carriage
    -- return at its end.
    sourceStrings =
      [ (k, ps)
      | source <- ["\"a\r\"", "\"\nb\"", "\"a$\"", "\"a$$\"", "\"a\\$\"", "''a$''", "''a$$''", "''a''$''", "''a'${b}''", "\"${b}$\""],
        NixString _ k ps <- [parsed source]
      ]

-- | Small expressions of every kind, in every position where parentheses or
-- spaces might be needed.
combinations :: [Syn.Expr]
combinations = concat [[context e | context <- contexts] | e <- atoms]
  where
    atoms =
      [ mkVar "a",
        mkInt 1,
        Syn.mkFloat 1.5,
        Syn.mkPath "./p",
        Syn.mkInterpolatedPath [Syn.mkStringLiteral "./p", Syn.mkInterpol (mkVar "a")],
        Syn.mkUri "https://x.org",
        Syn.mkEnvPath "nixpkgs",
        Syn.mkText "s",
        Syn.mkIndentedText "s",
        Syn.mkVarPath "a" ["b"],
        Syn.mkSelectOr (mkVar "a") (Syn.mkAttrs ("b" :| [])) (mkVar "c"),
        mkApp (mkVar "f") (mkVar "a"),
        mkApp (mkVar "f") (mkVar "or"),
        Syn.mkNeg (mkVar "a"),
        Syn.mkNeg (mkInt 1),
        Syn.mkNot (mkVar "a"),
        Syn.mkBinApp OpAdd (mkVar "a") (mkVar "b"),
        Syn.mkBinApp OpDiv (mkVar "a") (mkVar "b"),
        Syn.mkBinApp OpLT (mkVar "a") (mkVar "b"),
        Syn.mkBinApp OpUpdate (mkVar "a") (mkVar "b"),
        Syn.mkBinApp OpImpl (mkVar "a") (mkVar "b"),
        Syn.mkBinApp OpPipeInto (mkVar "a") (mkVar "b"),
        Syn.mkBinApp OpPipeFrom (mkVar "a") (mkVar "b"),
        Syn.mkHasAttr (mkVar "a") (Syn.mkAttrs ("b" :| [])),
        mkList [mkVar "a"],
        mkSet [Syn.mkBinding "a" (mkInt 1)],
        Syn.mkLam (Syn.mkVarPat "x") (mkVar "x"),
        Syn.mkLet [Syn.mkBinding "a" (mkInt 1)] (mkVar "a"),
        Syn.mkIf (mkVar "a") (mkVar "b") (mkVar "c")
      ]
    contexts =
      [ id,
        mkApp (mkVar "f"),
        (`mkApp` mkVar "a"),
        (`mkApp` mkVar "or"),
        \e -> mkList [e, mkVar "a"],
        \e -> mkList [mkVar "a", e],
        \e -> mkList [Syn.mkVarPath "a" ["b"], e],
        \e -> Syn.mkSelect e (Syn.mkAttrs ("b" :| [])),
        Syn.mkSelectOr (mkVar "a") (Syn.mkAttrs ("b" :| [])),
        Syn.mkNot,
        Syn.mkNeg,
        \e -> Syn.mkHasAttr e (Syn.mkAttrs ("b" :| [])),
        Syn.mkLam (Syn.mkVarPat "x"),
        \e -> Syn.mkLam (Syn.mkSetPat NixSetPatNoEllipsis Nothing [Syn.mkFormal "y" (Just e), Syn.mkFormal "z" Nothing]) (mkVar "y")
      ]
        <> concat [[Syn.mkBinApp op (mkVar "a"), \e -> Syn.mkBinApp op e (mkVar "a")] | op <- [minBound .. maxBound]]

-- | Remove all whitespace and comments, and the source spans.
stripTrivia :: Expr -> Expr
stripTrivia = set tokens (Tok [] Nothing)

triviaTests :: [TestTree]
triviaTests =
  [ testCase "comments before the root" $
      fileExpr (parsedFile "# hello\n1") ^. leadingTrivia @?= [LineComment " hello", Newline, Indent 0],
    testCase "comments at the end of a file" $
      fileTrailingTrivia (parsedFile "1\n# bye\n") @?= [Newline, Indent 0, LineComment " bye", Newline],
    testCase "comments before a binding" $
      parsed "{\n  # hello\n  x = 1; /* after */\n}" ^.. bindings . leadingTrivia
        @?= [[Newline, Indent 2, LineComment " hello", Newline, Indent 2]],
    testCase "comments before a closing token" $
      case parsed "[ a /* hello */ ]" of
        NixList a _ -> tokTrivia (listClose a) @?= [Whitespace " ", BlockComment " hello ", Whitespace " "]
        e -> assertFailure (show e),
    testCase "blank lines keep their spaces" $
      parsed "[\n  a\n  \n  b\n]" ^.. elements . leadingTrivia
        @?= [[Newline, Indent 2], [Newline, Whitespace "  ", Newline, Indent 2]],
    testCase "setting leading trivia" $
      exactPrint (parsed "f x" & leadingTrivia .~ [BlockComment " c "]) @?= "/* c */f x"
  ]

editedTrees :: [TestTree]
editedTrees =
  [ testCase "code built with Syn is laid out by the formatter" $
      exactPrint (fromSyn (mkSet [Syn.mkBinding "a" (mkList [mkInt 1, mkInt 2])]))
        @?= "{\n  a = [\n    1\n    2\n  ];\n}",
    testCase "a moved subtree follows the indentation of its new line" $
      exactPrint (replace (attr ["a"]) (fromSyn (mkSet [Syn.mkBinding "b" (mkInt 1)])) (parsed "{\n    a = 1;\n}"))
        @?= "{\n    a = {\n      b = 1;\n    };\n}",
    testCase "tokens that would run together are separated" $ do
      exactPrint (set (appArgument . leadingTrivia) [] (parsed "f /* c */ x")) @?= "f x"
      exactPrint (replace lamBody (mkVar "y") (parsed "x:(1)")) @?= "x: y"
      exactPrint (replace appArgument (Syn.mkPath "./x") (parsed "f(1)")) @?= "f ./x"
      exactPrint (over binary (\(_, l, r) -> (OpDiv, l, r)) (parsed "a+b")) @?= "a/ b"
      exactPrint (over binary (\(_, l, r) -> (OpDiv, l, r)) (fromSyn (Syn.mkBinApp OpAdd (mkVar "a") (mkVar "b")))) @?= "a / b"
      exactPrint (replace (binary . _2) (Syn.mkPath "./a") (parsed "x+1")) @?= "./a +1"
      exactPrint (replace (lamPat . formals . formalDefault) (Syn.mkUri "https://x.org") (parsed "{ a ? 1, b }: a")) @?= "{ a ? https://x.org , b }: a"
      exactPrint (replace appFunction (Syn.mkVarPath "a" ["b"]) (parsed "f or")) @?= "(a.b) or"
      exactPrint (set (lamPat . varPatName) "x" (parsed "_x:y")) @?= "x: y"
      exactPrint (set (binary . _2) (fromSyn (mkVar "a")) (parsed "(a)+https://x.org")) @?= "a+ https://x.org",
    testCase "a comment after a slash is separated" $
      exactPrint (set (binary . _3 . leadingTrivia) [BlockComment " c "] (parsed "a//b")) @?= "a// /* c */b",
    testCase "code from another text must forget its spans" $ do
      -- The span of 3 says it is at the start of the file.
      let setC v = setAttr ["c"] v (parsed "{ a = 1; }")
      has (enclosing @Binding (Range 0 0)) (setC (parsed "3")) @?= True
      has (enclosing @Binding (Range 0 0)) (setC (forgetSpans (parsed "3"))) @?= False,
    testCase "parentheses are added where needed" $ do
      let e = parsed "[ x 2 ]"
      exactPrint (replace (elements . filtered (has literal)) (fromSyn (mkApp (mkVar "f") (mkInt 1))) e)
        @?= "[ x (f 1) ]",
    testCase "parentheses keep the leading trivia" $
      exactPrint (replace appArgument (fromSyn (mkApp (mkVar "g") (mkVar "y"))) (parsed "f\n  x"))
        @?= "f\n  (g y)",
    testCase "paths and numbers are parenthesized before a dot" $
      exactPrint . (\v -> replace selectSubject (forgetSpans (parsed v)) (parsed "x.b")) <$> ["./a", "1", "https://x.org", "y"]
        @?= ["(./a).b", "(1).b", "(https://x.org).b", "y.b"],
    testCase "negative numbers are parenthesized as arguments" $
      exactPrint (over (appArgument . int) negate (parsed "f 1")) @?= "f (-1)",
    testCase "a default is added to a selection" $
      exactPrint (set selectWithDefault (Just (forgetSpans (parsed "d"))) (parsed "a.b")) @?= "a.b or d",
    testCase "a set becomes recursive" $
      exactPrint (recursive (parsed "{ a = 1; }")) @?= "rec { a = 1; }",
    testCase "keys that are not identifiers are quoted" $
      exactPrint (set (bindings . bindingKeys . keyName) "a b" (parsed "{ a = 1; }")) @?= "{ \"a b\" = 1; }",
    testCase "changed strings are escaped" $
      exactPrint (over (elements . string) (<> "${x}\"") (parsed "[ \"a\" ''b'' ]"))
        @?= "[ \"a\\${x}\\\"\" ''b''${x}\"'' ]",
    testCase "unchanged strings keep their spelling" $
      exactPrint (over string id (parsed "\"\\u\"")) @?= "\"\\u\"",
    testCase "text before a new interpolation is escaped" $ do
      let interpolation = NixStringInterpol freshAnn (fromSyn (mkVar "x"))
          append = \case
            NixString a k parts -> NixString a k (parts <> [interpolation])
            e -> e
      exactPrint (append (parsed "\"a$\"")) @?= "\"a\\$${x}\""
      exactPrint (append (parsed "''a$''")) @?= "''a''$${x}''",
    testCase "a part of an indented string prints as it is spelled" $
      exactPrint <$> toListOf (enclosing @StringPart (Range 3 3)) (parsed "''a''${b}''") @?= ["a''${b}"],
    testCase "code that cannot be written is refused" $ do
      let refused e = try (evaluate (exactPrint (fromSyn e))) >>= \case
            Left (ErrorCall _) -> pure ()
            Right printed -> assertFailure ("printed as " <> show printed)
      refused (mkVar "a b")
      refused (Syn.mkLam (Syn.mkVarPat "a b") (mkInt 1))
      refused (Syn.mkPath "./a b")
      refused (Syn.mkFloat (1 / 0))
      refused (mkList [mkVar "or"]),
    testCase "every parsed tree can be brought back with fromSyn" $
      mapM_ (\input -> evaluate (exactPrint (fromSyn (toSyn (parsed input))))) ParserSpec.examples
  ]
  where
    binary :: Traversal' Expr (BinaryOp, Expr, Expr)
    binary f = \case
      NixBinApp a op l r -> (\(op', l', r') -> NixBinApp a op' l' r') <$> f (op, l, r)
      e -> pure e
    varPatName :: Traversal' (NixFuncPat Ps) Text
    varPatName f = \case
      NixVarPat a x -> NixVarPat a <$> f x
      p -> pure p
    selectWithDefault :: Traversal' Expr (Maybe Expr)
    selectWithDefault f = \case
      NixSelect a e p d -> NixSelect a e p <$> f d
      e -> pure e
    recursive = \case
      NixSet a _ bs -> NixSet a NixSetRecursive bs
      e -> e
