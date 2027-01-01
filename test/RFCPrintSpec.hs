module RFCPrintSpec (tests) where

import Data.Data (Data, cast, gmapQ)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Lang.Annotation (TriviaItem (..))
import Nix.Lang.Parser (parseErrorMessage, parseExpr, parseFile)
import Nix.Lang.RFCPrint
import Nix.Lang.Types.Ps (File (..), toSyn)
import Prettyprinter (defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.Text (renderStrict)
import Nix.Lang.Types.Syn
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit
import Util

tests :: TestTree
tests =
  testGroup
    "rfc print"
    [ testGroup "formatting" (formatsTo <$> examples),
      testCase "nixfmt leaves the output unchanged (if found)" nixfmtFixedPoint,
      testCase "files start with comments and end with a line break" $ do
        formatFile ["Generated, do not edit.", "", "two\nlines"] (mkSet []) @?= "# Generated, do not edit.\n#\n# two\n# lines\n{ }\n"
        formatFile [] (mkInt 1) @?= "1\n",
      testGroup "reformatting" ((reformats <$> reformatExamples) <> [reformats (x, x) | x <- unchangedByReformat]),
      testCase "reformatting an expression" $
        reformatExpr (parsed "{a=1; # one\nb=[2 3];}") @?= "{\n  a = 1; # one\n  b = [ 2 3 ];\n}",
      testCase "a document to embed" $
        renderStrict (layoutPretty defaultLayoutOptions ("x = " <> formatDoc (mkList [mkInt 1]) <> ";")) @?= "x = [ 1 ];",
      nixpkgsReformats
    ]

longUrl :: Text
longUrl = "https://example.org/" <> T.replicate 90 "x" <> ".tar.gz"

-- | Formatting gives the expected text, which parses back to the same tree.
formatsTo :: (String, Expr, Text) -> TestTree
formatsTo (name, e, expected) = testCase name $ do
  formatExpr e @?= expected
  case parseExpr (formatExpr e) of
    Left err -> assertFailure (parseErrorMessage err)
    Right e' -> assertBool ("parses back as " <> show (toSyn e')) (sameCode (toSyn e') e)

examples :: [(String, Expr, Text)]
examples =
  [ ( "a long string is not broken",
      mkSet [mkBinding "src" (mkApp (mkVar "fetchurl") (mkSet [mkBinding "url" (mkText longUrl), mkBinding "hash" (mkText "sha256-AAAA")]))],
      "{\n  src = fetchurl {\n    url = \"" <> longUrl <> "\";\n    hash = \"sha256-AAAA\";\n  };\n}"
    ),
    ("argument in parentheses", mkApp (mkVar "f") (mkBinApp OpAdd (mkInt 1) (mkInt 2)), "f (1 + 2)"),
    ("application chain", mkApp (mkApp (mkVar "f") (mkVar "x")) (mkVar "y"), "f x y"),
    ("binary precedence", mkBinApp OpMul (mkPar (mkBinApp OpAdd (mkInt 1) (mkInt 2))) (mkInt 3), "(1 + 2) * 3"),
    ("missing parentheses are added", mkBinApp OpMul (mkBinApp OpAdd (mkInt 1) (mkInt 2)) (mkInt 3), "(1 + 2) * 3"),
    ("right associative concatenation", mkBinApp OpConcat (mkVar "a") (mkBinApp OpConcat (mkVar "b") (mkVar "c")), "a ++ b ++ c"),
    ("right associative update", mkBinApp OpUpdate (mkVar "a") (mkBinApp OpUpdate (mkVar "b") (mkVar "c")), "a // b // c"),
    ("right associative implication", mkBinApp OpImpl (mkVar "a") (mkBinApp OpImpl (mkVar "b") (mkVar "c")), "a -> b -> c"),
    ("a pipe", mkBinApp OpPipeInto (mkBinApp OpPipeInto (mkVar "a") (mkVar "f")) (mkVar "g"), "a |> f |> g"),
    ("a backward pipe", mkBinApp OpPipeFrom (mkVar "g") (mkBinApp OpPipeFrom (mkVar "f") (mkVar "a")), "g <| f <| a"),
    ("pipes in both directions", mkBinApp OpPipeInto (mkBinApp OpPipeFrom (mkVar "f") (mkVar "a")) (mkVar "g"), "(f <| a) |> g"),
    ("pipes in both directions, the other way", mkBinApp OpPipeFrom (mkBinApp OpPipeInto (mkVar "a") (mkVar "f")) (mkVar "b"), "(a |> f) <| b"),
    ("a lambda in a pipe", mkBinApp OpPipeInto (mkVar "a") (mkLam (mkVarPat "x") (mkVar "x")), "a |> (x: x)"),
    ( "a long pipe",
      mkBinApp OpPipeInto (mkBinApp OpPipeInto (mkVar "packages") (mkApp (mkVar "filter") (mkVar (T.replicate 50 "x")))) (mkApp (mkVar "map") (mkVar (T.replicate 50 "y"))),
      "packages\n|> filter " <> T.replicate 50 "x" <> "\n|> map " <> T.replicate 50 "y"
    ),
    ( "a pipe with an argument that spans lines",
      mkSet [mkBinding "a" (mkBinApp OpPipeInto (mkList [mkInt 1, mkInt 2]) (mkApp (mkVar "f") (mkSet [mkBinding "b" (mkInt 1)]))), mkBinding "c" (mkBinApp OpPipeInto (mkVar "x") (mkVar "f"))],
      "{\n  a =\n    [\n      1\n      2\n    ]\n    |> f {\n      b = 1;\n    };\n  c = x |> f;\n}"
    ),
    ("non-associative equality", mkBinApp OpEq (mkVar "a") (mkPar (mkBinApp OpEq (mkVar "b") (mkVar "c"))), "a == (b == c)"),
    ("negative argument", mkApp (mkVar "f") (mkNeg (mkInt 1)), "f (-1)"),
    ( "select default",
      mkApp (mkVar "f") (mkSelectOr (mkVar "cfg") (mkAttrs ("a" :| ["b"])) (mkIf (mkVar "cond") (mkInt 1) (mkInt 2))),
      "f (cfg.a.b or (if cond then 1 else 2))"
    ),
    ( "inherit scope",
      mkSet [mkInheritFrom (mkIf (mkVar "cond") (mkVar "pkg") (mkVar "fallback")) ["name"]],
      "{\n  inherit (if cond then pkg else fallback) name;\n}"
    ),
    ("empty list", mkList [], "[ ]"),
    ("empty set", mkSet [], "{ }"),
    ("empty recursive set", mkRecSet [], "rec { }"),
    ("empty let", mkLet [] (mkVar "x"), "let\nin\nx"),
    ("long list", mkList (mkInt <$> [1 .. 5]), "[\n  1\n  2\n  3\n  4\n  5\n]"),
    ("list elements in parentheses", mkList [mkApp (mkVar "f") (mkVar "x"), mkNeg (mkInt 1)], "[\n  (f x)\n  (-1)\n]"),
    ("many inherited names", mkSet [mkInherit ["a", "b", "c", "d"]], "{\n  inherit\n    a\n    b\n    c\n    d\n    ;\n}"),
    ( "many names inherited from a scope",
      mkSet [mkInheritFrom (mkVar "pkgs") ["a", "b", "c", "d"]],
      "{\n  inherit (pkgs)\n    a\n    b\n    c\n    d\n    ;\n}"
    ),
    ( "nested set",
      mkSet [mkBinding "x" (mkSet [mkBinding "a" (mkInt 1), mkBinding "b" (mkInt 2)])],
      "{\n  x = {\n    a = 1;\n    b = 2;\n  };\n}"
    ),
    ( "let as a binding value",
      mkSet [mkBinding "x" (mkLet [mkBinding "a" (mkInt 1)] (mkVar "a"))],
      "{\n  x =\n    let\n      a = 1;\n    in\n    a;\n}"
    ),
    ("empty set pattern", mkLam (mkSetPat NixSetPatNoEllipsis Nothing []) (mkVar "body"), "{ }: body"),
    ("ellipsis-only set pattern", mkLam (mkSetPat NixSetPatEllipsis Nothing []) (mkVar "body"), "{ ... }: body"),
    ( "set pattern",
      mkLam (mkSetPat NixSetPatNoEllipsis Nothing [mkFormal "a" Nothing, mkFormal "b" (Just (mkInt 1))]) (mkVar "body"),
      "{\n  a,\n  b ? 1,\n}:\nbody"
    ),
    ( "set pattern with a name and an ellipsis",
      mkLam
        (mkSetPat NixSetPatEllipsis (Just (mkSetPatAs NixSetPatAsLeading "args")) [mkFormal "x" Nothing, mkFormal "y" (Just (mkInt 1))])
        (mkVar "x"),
      "args@{\n  x,\n  y ? 1,\n  ...\n}:\nx"
    ),
    ( "recursive set",
      mkRecSet [mkBinding "a" (mkInt 1), mkBinding "b" (mkList [mkInt 1, mkInt 2])],
      "rec {\n  a = 1;\n  b = [\n    1\n    2\n  ];\n}"
    ),
    ("let", mkLet [mkBinding "a" (mkInt 1), mkBinding "b" (mkVar "a")] (mkVar "b"), "let\n  a = 1;\n  b = a;\nin\nb"),
    ("with", mkWith (mkVar "pkgs") (mkApp (mkVar "callPackage") (mkVar "drv")), "with pkgs; callPackage drv"),
    ("with a set", mkWith (mkVar "pkgs") (mkSet [mkBinding "a" (mkInt 1), mkBinding "b" (mkInt 2)]), "with pkgs;\n{\n  a = 1;\n  b = 2;\n}"),
    ("assert", mkAssert (mkVar "cond") (mkApp (mkVar "f") (mkVar "x")), "assert cond;\nf x"),
    ("assert with a set", mkAssert (mkVar "cond") (mkSet [mkBinding "a" (mkInt 1), mkBinding "b" (mkInt 2)]), "assert cond;\n{\n  a = 1;\n  b = 2;\n}"),
    ("if", mkIf (mkVar "cond") (mkVar "yes") (mkVar "no"), "if cond then yes else no"),
    ("else if", mkIf (mkVar "a") (mkVar "b") (mkIf (mkVar "c") (mkVar "d") (mkVar "e")), "if a then\n  b\nelse if c then\n  d\nelse\n  e"),
    ( "set argument",
      mkApp (mkApp (mkVar "f") (mkSet [mkBinding "a" (mkInt 1), mkBinding "b" (mkInt 2)])) (mkVar "x"),
      "f {\n  a = 1;\n  b = 2;\n} x"
    ),
    ( "let argument",
      mkApp (mkApp (mkVar "f") (mkLet [mkBinding "a" (mkInt 1)] (mkVar "a"))) (mkVar "z"),
      "f (\n  let\n    a = 1;\n  in\n  a\n) z"
    ),
    ("string escapes", mkText "a\n${b}\"", "\"a\\n\\${b}\\\"\""),
    ("indented string", mkIndentedText "\n  a\n    ${b}''\n", "''\n  a\n    ''${b}'''\n''"),
    ( "nested indented string",
      mkSet [mkBinding "x" (mkIndentedText "\na\n  b\n")],
      "{\n  x = ''\n    a\n      b\n  '';\n}"
    ),
    ( "indented string that starts with text",
      mkSet [mkBinding "x" (mkIndentedText "mkdir $out\n  cp -r * $out\n")],
      "{\n  x = ''\n    mkdir $out\n      cp -r * $out\n  '';\n}"
    ),
    ( "with an application on several lines",
      mkWith (mkVar "pkgs") (mkApp (mkVar "f") (mkSet [mkBinding "a" (mkInt 1)])),
      "with pkgs;\nf {\n  a = 1;\n}"
    ),
    ( "with a set as a value",
      mkSet [mkBinding "meta" (mkWith (mkVar "lib") (mkSet [mkBinding "a" (mkInt 1)]))],
      "{\n  meta = with lib; {\n    a = 1;\n  };\n}"
    ),
    ("list of one element", mkSet [mkBinding "a" (mkList [mkVar "unzip"])], "{\n  a = [ unzip ];\n}"),
    ("list of two elements", mkSet [mkBinding "a" (mkList [mkVar "x", mkVar "y"])], "{\n  a = [\n    x\n    y\n  ];\n}"),
    ( "list as an operand",
      mkSet [mkBinding "a" (mkBinApp OpConcat (mkList [mkText "out"]) (mkVar "extra"))],
      "{\n  a = [\n    \"out\"\n  ]\n  ++ extra;\n}"
    ),
    ( "chain of operators on several lines",
      mkBinApp OpConcat (mkApp (mkVar "f") (mkList [mkVar "x"])) (mkBinApp OpConcat (mkApp (mkVar "g") (mkList [mkVar "y"])) (mkList [mkVar "z", mkVar "w"])),
      "f [ x ]\n++ g [ y ]\n++ [\n  z\n  w\n]"
    ),
    ( "update with a set",
      mkSet [mkBinding "meta" (mkBinApp OpUpdate (mkSelect (mkVar "old") (mkAttrs ("meta" :| []))) (mkSet [mkBinding "a" (mkInt 1)]))],
      "{\n  meta = old.meta // {\n    a = 1;\n  };\n}"
    ),
    ( "attributes of a variable",
      mkApp (mkVarPath "dockerTools" ["pullImage"]) (mkSet [mkBinding "imageName" (mkText "alpine")]),
      "dockerTools.pullImage {\n  imageName = \"alpine\";\n}"
    ),
    ("attributes that need quotes", mkVarPath "lib" ["2.0", "if", "x"], "lib.\"2.0\".\"if\".x"),
    ("argument set of names", mkLam (mkFormals ["lib", "stdenv"]) (mkVar "lib"), "{\n  lib,\n  stdenv,\n}:\nlib"),
    ( "names that need quotes and values that need escapes",
      mkSet [mkBinding "if" (mkText "1.0\"; x = \"${y}\\"), mkBinding "Cargo.lock" (mkText "a")],
      "{\n  \"if\" = \"1.0\\\"; x = \\\"\\${y}\\\\\";\n  \"Cargo.lock\" = \"a\";\n}"
    ),
    ("quoted attribute", mkSet [mkNormalBinding (mkAttrPath (mkQuotedAttr "a b" :| [])) (mkInt 1)], "{\n  \"a b\" = 1;\n}"),
    ("path", mkInterpolatedPath [mkStringLiteral "./a-", mkInterpol (mkVar "b")], "./a-${b}"),
    ("float", mkFloat 2.5, "2.5"),
    ("selection from a path", mkSelect (mkPath "./a") (mkAttrs ("b" :| [])), "(./a).b"),
    ("selection from a number", mkSelect (mkInt 1) (mkAttrs ("b" :| [])), "(1).b"),
    ("selection from zero", mkSelect (mkInt 0) (mkAttrs ("b" :| [])), "(0).b"),
    ("selection from a float", mkSelect (mkFloat 1.5) (mkAttrs ("b" :| [])), "(1.5).b"),
    ("literals that would run into an interpolation", mkString [mkStringLiteral "$", mkStringLiteral "{x}"], "\"\\${x}\""),
    ("text before an interpolation", mkString [mkStringLiteral "a$", mkInterpol (mkVar "x")], "\"a\\$${x}\""),
    ("an indented string that ends with a quote", mkIndentedText "a'", "''a''\\'''"),
    ("or as an argument", mkApp (mkVar "f") (mkVar "or"), "f or"),
    ("or after an application", mkApp (mkApp (mkVar "g") (mkVar "f")) (mkVar "or"), "(g f) or"),
    ("or after a selection", mkApp (mkVarPath "a" ["b"]) (mkVar "or"), "(a.b) or"),
    ("an application to or as an argument", mkApp (mkVar "g") (mkApp (mkVar "f") (mkVar "or")), "g f or"),
    ("a selection from an application to or", mkSelect (mkApp (mkVar "f") (mkVar "or")) (mkAttrs ("b" :| [])), "(f or).b"),
    ("comparisons do not chain", mkBinApp OpLT (mkBinApp OpLT (mkVar "a") (mkVar "b")) (mkVar "c"), "(a < b) < c"),
    ("double negation", mkNot (mkNot (mkVar "a")), "!!a"),
    ("negation of a negative number", mkNeg (mkNeg (mkInt 1)), "--1")
  ]

-- | The output of the formatter is already formatted, according to nixfmt.
nixfmtFixedPoint :: Assertion
nixfmtFixedPoint =
  findExecutable "nixfmt" >>= \case
    Nothing -> putStrLn "nixfmt not found, skipped"
    Just nixfmt -> mapM_ (check nixfmt) [e | (_, e, _) <- examples]
  where
    check nixfmt e = do
      let formatted = T.unpack (formatExpr e) <> "\n"
      (code, out, err) <- readProcessWithExitCode nixfmt [] formatted
      case code of
        ExitSuccess -> out @?= formatted
        ExitFailure n -> assertFailure ("nixfmt exited with " <> show n <> ":\n" <> err)

-- | Reformatting every twentieth file of nixpkgs keeps its code and its
-- comments, and reformatting the result changes nothing.
nixpkgsReformats :: TestTree
nixpkgsReformats = nixpkgsTest "nixpkgs reformats (if found)" everyTwentieth $ \f input -> case parseFile f input of
  Left err -> Just ("does not parse\n" <> parseErrorMessage err)
  Right file -> case parseFile f (reformat file) of
    Left err -> Just ("output does not parse\n" <> parseErrorMessage err)
    Right file'
      | not (sameCode (toSyn (fileExpr file')) (toSyn (fileExpr file))) -> Just "output is different code"
      | comments file' /= comments file -> Just "comments differ"
      | reformat file' /= reformat file -> Just "reformatting again changes the output"
      | otherwise -> Nothing

-- | All comments in a tree, in order.
comments :: (Data a) => a -> [Text]
comments x = case cast x of
  Just (LineComment t) -> ["#" <> t]
  Just (BlockComment t) -> ["/*" <> t <> "*/"]
  _ -> concat (gmapQ comments x)

reformats :: (Text, Text) -> TestTree
reformats (input, expected) = testCase (show input) $ reformat (parsedFile input) @?= expected <> "\n"

-- | Parsed code that reformatting leaves as it is: comments stay, and
-- containers stay on one line if they were.
unchangedByReformat :: [Text]
unchangedByReformat =
  [ "[ 1 2 ]",
    -- Without the space, this would be the path @-./a@.
    "- ./a 1",
    "let a = 1; b = a; in b",
    "\"${[ 1 2 ]}\"",
    "./${[ 1 2 ]}",
    "# hello\n1",
    "1\n# bye",
    "# first\n\n# second\n1",
    "{\n  # before x\n  x = 1;\n}",
    "{\n\n  # before x\n  x = 1;\n}",
    "{\n  x = 1;\n\n  # before y\n  y = 2;\n}",
    "{\n  # before inherit\n  inherit x;\n}",
    "{\n  x = 1; # after x\n  y = 2;\n}",
    "[\n  1\n  # last\n]",
    "let # about a\n  a = 1;\nin\na",
    "{ lib }:\n\n# about the body\nlib",
    "{\n  a = [\n    1\n  ]\n  ++ b;\n}",
    "{\n  f =\n    a: b:\n    let\n      c = 1;\n    in\n    c;\n}",
    "f { inherit a; } x",
    "''\n    a\n      b\n  ''"
  ]

-- | Parsed code that reformatting changes, and the result.
reformatExamples :: [(Text, Text)]
reformatExamples =
  [ ("[\n  1 2\n]", "[\n  1\n  2\n]"),
    ("f   x", "f x"),
    ( "{ stdenv # the stdenv\n, lib\n  # about b\n, b ? 1 /* one */\n, ...\n}:\nb",
      "{\n  stdenv, # the stdenv\n  lib,\n  # about b\n  b ? 1, /* one */\n  ...\n}:\nb"
    )
  ]
