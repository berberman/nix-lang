module ParserSpec (tests, examples) where

import Data.Either (isLeft, isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Nix.Lang.Annotation
import Nix.Lang.ExactPrint (sourceSpan)
import Nix.Lang.Parser
import Nix.Lang.Types.Ps (toSyn, toSynBinding)
import Nix.Lang.Types.Syn
import Test.Tasty
import Test.Tasty.HUnit
import Util

tests :: TestTree
tests =
  testGroup
    "parser"
    [ testGroup "literals and atoms" (parsesTo <$> atoms),
      testGroup "strings and paths" (parsesTo <$> strings),
      testGroup "sets and bindings" (parsesTo <$> sets),
      testGroup "functions and keywords" (parsesTo <$> functions),
      testGroup "operators" (parsesTo <$> operators),
      testGroup "invalid syntax" (rejects "parses, although Nix rejects it" <$> invalid),
      testGroup "unsupported syntax" (rejects "is supported now" <$> unsupported),
      testCase "source spans" sourceSpans,
      testCase "bindings" $ do
        toSynBinding <$> parseBinding " a.b = 1; # one" @?= Right (mkNormalBinding (mkAttrs ("a" :| ["b"])) (mkInt 1))
        toSynBinding <$> parseBinding "inherit (pkgs) hello;" @?= Right (mkInheritFrom (mkVar "pkgs") ["hello"])
        assertBool "a binding needs a semicolon" (isLeft (parseBinding "a = 1"))
        assertBool "an expression is not a binding" (isLeft (parseBinding "1")),
      -- Nix only allows this if the name is a plain string.
      testCase "an interpolated name in an inherit is accepted, although Nix rejects it" $
        assertBool "does not parse" (isRight (parseExpr "{ inherit ${a}; }"))
    ]

parsesTo :: (Text, Expr) -> TestTree
parsesTo (input, expected) =
  testCase (show input) $
    either (assertFailure . parseErrorMessage) (\e -> toSyn e @?= expected) (parseExpr input)

rejects :: String -> Text -> TestTree
rejects message input = testCase (show input) $ assertBool message (isLeft (parseExpr input))

-- | The inputs of all the examples that parse.
examples :: [Text]
examples = fst <$> concat [atoms, strings, sets, functions, operators]

atoms :: [(Text, Expr)]
atoms =
  [ ("233", mkInt 233),
    ("2.33", mkFloat 2.33),
    ("1.0e3", mkFloat 1000),
    -- Floats as Nix reads them: a dot is needed, and is enough.
    (".5", mkFloat 0.5),
    ("1.", mkFloat 1),
    ("1.e3", mkFloat 1000),
    ("1.5E-3", mkFloat 0.0015),
    ("[ 1e3 ]", mkList [mkInt 1, mkVar "e3"]),
    ("x.1", mkApp (mkVar "x") (mkFloat 0.1)),
    ("01.5", mkApp (mkInt 1) (mkFloat 0.5)),
    ("1.{}", mkApp (mkFloat 1) (mkSet [])),
    ("[1..1]", mkList [mkFloat 1, mkFloat 0.1]),
    ("[1.2.3]", mkList [mkFloat 1.2, mkFloat 0.3]),
    ("0.e1", mkSelect (mkInt 0) (mkAttrs ("e1" :| []))),
    -- A keyword followed by an operator is still a keyword.
    ("true+1", mkBinApp OpAdd mkTrue (mkInt 1)),
    ("https://x.org/a'b", mkUri "https://x.org/a'b"),
    ("a<b>c", mkApp (mkApp (mkVar "a") (mkEnvPath "b")) (mkVar "c")),
    ("true", mkTrue),
    ("false", mkFalse),
    ("null", mkNull),
    ("https://www.example.com", mkUri "https://www.example.com"),
    ("hello_world", mkVar "hello_world"),
    ("a'-b", mkVar "a'-b"),
    ("(1)", mkPar (mkInt 1)),
    ("<nixpkgs/nixos>", mkEnvPath "nixpkgs/nixos"),
    ("[1 2 3]", mkList [mkInt 1, mkInt 2, mkInt 3]),
    ("[ f x ]", mkList [mkVar "f", mkVar "x"]),
    ("-5", mkNeg (mkInt 5)),
    ("# comment\n1 /* another */", mkInt 1),
    -- A slash that is not followed by more of a path ends it.
    ("1/*c*/", mkInt 1),
    ("1+/**/1", mkBinApp OpAdd (mkInt 1) (mkInt 1)),
    ("a./**/b", mkSelect (mkVar "a") (mkAttrs ("b" :| []))),
    ("a/ b", mkBinApp OpDiv (mkVar "a") (mkVar "b")),
    ("a//b", mkBinApp OpUpdate (mkVar "a") (mkVar "b")),
    ("1+-1", mkBinApp OpAdd (mkInt 1) (mkNeg (mkInt 1))),
    ("a&&!b", mkBinApp OpAnd (mkVar "a") (mkNot (mkVar "b"))),
    -- @-@ can be part of a name.
    ("a--b", mkVar "a--b"),
    ("a->b", mkBinApp OpGT (mkVar "a-") (mkVar "b")),
    ("--1", mkNeg (mkNeg (mkInt 1))),
    ("- -a", mkNeg (mkNeg (mkVar "a"))),
    ("!!a", mkNot (mkNot (mkVar "a"))),
    ("a -> b", mkBinApp OpImpl (mkVar "a") (mkVar "b")),
    ("./${a}", mkInterpolatedPath [mkStringLiteral "./", mkInterpol (mkVar "a")])
  ]

strings :: [(Text, Expr)]
strings =
  [ ("\"a${b}c\"", mkString [mkStringLiteral "a", mkInterpol (mkVar "b"), mkStringLiteral "c"]),
    ("\"\\n\\t\\\\\\$\\x\"", mkText "\n\t\\$x"),
    ("\"$${a}\"", mkText "$${a}"),
    ("\"$$${a}\"", mkString [mkStringLiteral "$$", mkInterpol (mkVar "a")]),
    ("''$${a}''", mkIndentedText "$${a}"),
    ("''$$${a}''", mkIndentedString [mkStringLiteral "$$", mkInterpol (mkVar "a")]),
    ("''''\\${b}''", mkIndentedText "${b}"),
    ("\"a$\"", mkText "a$"),
    ("\"a\r\nb\rc\r\r\n\"", mkText "a\nb\nc\n\n"),
    ("\"a\\\r\nb\\r\nc\"", mkText "a\r\nb\r\nc"),
    ("\"a\r${b}\n\"", mkString [mkStringLiteral "a\n", mkInterpol (mkVar "b"), mkStringLiteral "\n"]),
    ("{ \"a\r\nb\" = 1; }", mkSet [mkNormalBinding (mkAttrPath (mkQuotedAttr "a\nb" :| [])) (mkInt 1)]),
    ("''a\r\nb\rc''", mkIndentedText "a\r\nb\rc"),
    ("''a${b}c''", mkIndentedString [mkStringLiteral "a", mkInterpol (mkVar "b"), mkStringLiteral "c"]),
    ("''\n  a\n    b\n''", mkIndentedText "\n  a\n    b\n"),
    ("'''''''$''\\n''", mkIndentedText "''$\n"),
    ("./nix", mkPath "./nix"),
    ("_/foo", mkPath "_/foo"),
    ("abc/foo", mkPath "abc/foo"),
    ("rec/foo", mkPath "rec/foo"),
    ("let/foo", mkPath "let/foo"),
    ("if/foo", mkPath "if/foo"),
    ("a~/b", mkApp (mkVar "a") (mkPath "~/b")),
    ("a'b./c", mkApp (mkVar "a'b") (mkPath "./c")),
    ("a_b:c", mkLam (mkVarPat "a_b") (mkVar "c")),
    ("x'y:1", mkLam (mkVarPat "x'y") (mkInt 1)),
    ("a-b:c", mkUri "a-b:c"),
    ("true:x", mkUri "true:x"),
    ("if:x", mkUri "if:x"),
    ("let:x", mkUri "let:x"),
    ("rec:x", mkUri "rec:x"),
    ("true.a:b", mkUri "true.a:b"),
    ("1 # a\rb", mkApp (mkInt 1) (mkVar "b")),
    ("[ .5 3 ]", mkList [mkFloat 0.5, mkInt 3]),
    ("[ .5 e3 ]", mkList [mkFloat 0.5, mkVar "e3"]),
    ("[ 1https://x.org ]", mkList [mkInt 1, mkUri "https://x.org"]),
    ("(a)+https://x.org", mkBinApp OpAdd (mkPar (mkVar "a")) (mkUri "https://x.org")),
    ("~/${a}", mkInterpolatedPath [mkStringLiteral "~/", mkInterpol (mkVar "a")]),
    ("./${a}*2", mkBinApp OpMul (mkInterpolatedPath [mkStringLiteral "./", mkInterpol (mkVar "a")]) (mkInt 2)),
    ("./${a}+1", mkInterpolatedPath [mkStringLiteral "./", mkInterpol (mkVar "a"), mkStringLiteral "+1"]),
    ("~/foo.nix", mkPath "~/foo.nix"),
    ( "./${a}-${b}/c/d${e}",
      mkInterpolatedPath
        [ mkStringLiteral "./",
          mkInterpol (mkVar "a"),
          mkStringLiteral "-",
          mkInterpol (mkVar "b"),
          mkStringLiteral "/c/d",
          mkInterpol (mkVar "e")
        ]
    ),
    -- One slash too many before the first interpolation, any number after it.
    ("/a//b/${c}///d", mkInterpolatedPath [mkStringLiteral "/a//b/", mkInterpol (mkVar "c"), mkStringLiteral "///d"]),
    ("./a//${b}", mkInterpolatedPath [mkStringLiteral "./a//", mkInterpol (mkVar "b")]),
    ("~/${a}//b", mkInterpolatedPath [mkStringLiteral "~/", mkInterpol (mkVar "a"), mkStringLiteral "//b"]),
    ("/a${\"//b/\"}c//d", mkInterpolatedPath [mkStringLiteral "/a", mkInterpol (mkText "//b/"), mkStringLiteral "c//d"]),
    ("a//b/${c}", mkBinApp OpUpdate (mkVar "a") (mkInterpolatedPath [mkStringLiteral "b/", mkInterpol (mkVar "c")])),
    -- A path is read from its first character, even if that is a sign or a dot.
    ("a -b/c", mkApp (mkVar "a") (mkPath "-b/c")),
    ("(a)+b/c", mkApp (mkPar (mkVar "a")) (mkPath "+b/c")),
    ("a ++/b", mkApp (mkVar "a") (mkPath "++/b")),
    ("(a).b/c", mkApp (mkPar (mkVar "a")) (mkPath ".b/c")),
    ("-1/2", mkPath "-1/2"),
    ("-./a", mkPath "-./a"),
    ("- ./a", mkNeg (mkPath "./a")),
    ("a - b/c", mkBinApp OpSub (mkVar "a") (mkPath "b/c")),
    ("a -b / c", mkBinApp OpSub (mkVar "a") (mkBinApp OpDiv (mkVar "b") (mkVar "c")))
  ]

sets :: [(Text, Expr)]
sets =
  [ ("{ }", mkSet []),
    ("rec { k = 233; }", mkRecSet [mkBinding "k" (mkInt 233)]),
    ("{ a.b.c = 1; }", mkSet [mkNormalBinding (mkAttrs ("a" :| ["b", "c"])) (mkInt 1)]),
    ("{ inherit (s) m g; }", mkSet [mkInheritFrom (mkVar "s") ["m", "g"]]),
    ("{ inherit; }", mkSet [mkInherit []]),
    ("{ inherit (a); }", mkSet [mkInheritFrom (mkVar "a") []]),
    ("{ inherit (a) ${\"b\"}; }", mkSet [NixInheritBinding () (Just (mkVar "a")) [mkInterpolAttr (mkText "b")]]),
    ("{ inherit a \"b\"; }", mkSet [NixInheritBinding () Nothing [mkAttr "a", mkQuotedAttr "b"]]),
    ( "{ \"${dynamic}\".${attr} = g; }",
      mkSet
        [ mkNormalBinding
            (mkAttrPath (mkStringAttr [mkInterpol (mkVar "dynamic")] :| [mkInterpolAttr (mkVar "attr")]))
            (mkVar "g")
        ]
    ),
    ("{ \"a b\" = 1; }", mkSet [mkNormalBinding (mkAttrPath (mkQuotedAttr "a b" :| [])) (mkInt 1)]),
    ("let x = 1; in x", mkLet [mkBinding "x" (mkInt 1)] (mkVar "x")),
    ("a.b.c", mkSelect (mkVar "a") (mkAttrs ("b" :| ["c"]))),
    ("a.b.c or d.e", mkSelectOr (mkVar "a") (mkAttrs ("b" :| ["c"])) (mkSelect (mkVar "d") (mkAttrs ("e" :| [])))),
    ("a.b or~/c", mkSelectOr (mkVar "a") (mkAttrs ("b" :| [])) (mkPath "~/c")),
    ("a.b or c d", mkApp (mkSelectOr (mkVar "a") (mkAttrs ("b" :| [])) (mkVar "c")) (mkVar "d")),
    -- Nix reads @or@ as a variable after a term without a selection only,
    -- and @f or@ binds like a selection.
    ("f or", mkApp (mkVar "f") (mkVar "or")),
    ("g f or", mkApp (mkVar "g") (mkApp (mkVar "f") (mkVar "or"))),
    ("[ f or 1 ]", mkList [mkApp (mkVar "f") (mkVar "or"), mkInt 1]),
    ("(f) or", mkApp (mkPar (mkVar "f")) (mkVar "or")),
    ("a.b or c or", mkSelectOr (mkVar "a") (mkAttrs ("b" :| [])) (mkApp (mkVar "c") (mkVar "or"))),
    ("x.or", mkSelect (mkVar "x") (mkAttrs ("or" :| []))),
    ("{ inherit or; }", mkSet [mkInherit ["or"]]),
    ("a ? b.c", mkHasAttr (mkVar "a") (mkAttrs ("b" :| ["c"])))
  ]

functions :: [(Text, Expr)]
functions =
  [ ("x: x", mkLam (mkVarPat "x") (mkVar "x")),
    ( "{x ? 1, y ? {}, ...}: x",
      mkLam
        (mkSetPat NixSetPatEllipsis Nothing [mkFormal "x" (Just (mkInt 1)), mkFormal "y" (Just (mkSet []))])
        (mkVar "x")
    ),
    ("{x,}: x", mkLam (mkSetPat NixSetPatNoEllipsis Nothing [mkFormal "x" Nothing]) (mkVar "x")),
    ("{x}@a: x", mkLam (mkSetPat NixSetPatNoEllipsis (Just (mkSetPatAs NixSetPatAsTrailing "a")) [mkFormal "x" Nothing]) (mkVar "x")),
    ("a@{x}: x", mkLam (mkSetPat NixSetPatNoEllipsis (Just (mkSetPatAs NixSetPatAsLeading "a")) [mkFormal "x" Nothing]) (mkVar "x")),
    ("{ }: 1", mkLam (mkSetPat NixSetPatNoEllipsis Nothing []) (mkInt 1)),
    ("with l; 1", mkWith (mkVar "l") (mkInt 1)),
    ("assert a; b", mkAssert (mkVar "a") (mkVar "b")),
    ("if a then b else c", mkIf (mkVar "a") (mkVar "b") (mkVar "c")),
    ("a b c", mkApp (mkApp (mkVar "a") (mkVar "b")) (mkVar "c"))
  ]

operators :: [(Text, Expr)]
operators =
  [ ( "a >= b || c < d && e == f",
      mkBinApp
        OpOr
        (mkBinApp OpGE (mkVar "a") (mkVar "b"))
        (mkBinApp OpAnd (mkBinApp OpLT (mkVar "c") (mkVar "d")) (mkBinApp OpEq (mkVar "e") (mkVar "f")))
    ),
    ("!true || -5 == -5", mkBinApp OpOr (mkNot mkTrue) (mkBinApp OpEq (mkNeg (mkInt 5)) (mkNeg (mkInt 5)))),
    ("a ++ b ++ c", mkBinApp OpConcat (mkVar "a") (mkBinApp OpConcat (mkVar "b") (mkVar "c"))),
    ("a - b - c", mkBinApp OpSub (mkBinApp OpSub (mkVar "a") (mkVar "b")) (mkVar "c")),
    ("a -> b -> c", mkBinApp OpImpl (mkVar "a") (mkBinApp OpImpl (mkVar "b") (mkVar "c"))),
    ("a // b // c", mkBinApp OpUpdate (mkVar "a") (mkBinApp OpUpdate (mkVar "b") (mkVar "c"))),
    ("f x + g y", mkBinApp OpAdd (mkApp (mkVar "f") (mkVar "x")) (mkApp (mkVar "g") (mkVar "y"))),
    ("a ? b && c", mkBinApp OpAnd (mkHasAttr (mkVar "a") (mkAttrs ("b" :| []))) (mkVar "c")),
    ("a < b == c", mkBinApp OpEq (mkBinApp OpLT (mkVar "a") (mkVar "b")) (mkVar "c")),
    ("a |> f |> g", mkBinApp OpPipeInto (mkBinApp OpPipeInto (mkVar "a") (mkVar "f")) (mkVar "g")),
    ("g <| f <| a", mkBinApp OpPipeFrom (mkVar "g") (mkBinApp OpPipeFrom (mkVar "f") (mkVar "a"))),
    ("(f <| a) |> g", mkBinApp OpPipeInto (mkPar (mkBinApp OpPipeFrom (mkVar "f") (mkVar "a"))) (mkVar "g")),
    ("a -> b |> f", mkBinApp OpPipeInto (mkBinApp OpImpl (mkVar "a") (mkVar "b")) (mkVar "f")),
    ("f <| a -> b", mkBinApp OpPipeFrom (mkVar "f") (mkBinApp OpImpl (mkVar "a") (mkVar "b"))),
    ("x: x |> f a", mkLam (mkVarPat "x") (mkBinApp OpPipeInto (mkVar "x") (mkApp (mkVar "f") (mkVar "a")))),
    ("a<|b", mkBinApp OpPipeFrom (mkVar "a") (mkVar "b")),
    ("a<b|>c", mkBinApp OpPipeInto (mkBinApp OpLT (mkVar "a") (mkVar "b")) (mkVar "c")),
    ("a|>-b/c", mkBinApp OpPipeInto (mkVar "a") (mkPath "-b/c"))
  ]

-- | Nix accepts these, but we do not.
unsupported :: [Text]
unsupported =
  [ "let { x = 233; body = x; }",
    "a ? b ? c",
    "1 + !a",
    "-!a"
  ]

-- | Nix rejects these too.
invalid :: [Text]
invalid =
  [ "a == b == c",
    "a < b < c",
    "a <= b > c",
    "a |> f <| b",
    "f <| a |> g",
    "a |> x: x",
    "f <| x: x",
    "a | > f",
    "[ a |> f ]",
    "{ é = 1; }",
    "or",
    "(or)",
    "[ or ]",
    "x: or",
    "or: 1",
    "{ or }: 1",
    "a.b or",
    "f or or",
    "~a/b",
    "<>",
    "<a/>",
    "./a/",
    "a/b/ c",
    "/a${b}/",
    "a/b//c",
    "/a//b//c/${d}",
    "/a///${b}",
    "(a). b/c",
    "a ? b/c",
    "a ? b /c",
    "{ a }@b:c",
    "{ inherit (a) ''b''; }",
    "0.",
    "let in",
    "{ a = 1 }",
    "\"unterminated",
    "${\"a\"}",
    "${\"/a\"}/b",
    "a${\"b\"}/c",
    "/a\\${\"b\"}",
    "<a/${\"b\"}>",
    ";-)"
  ]

sourceSpans :: Assertion
sourceSpans = do
  let e = parsed "{\n  a = 1;\n}"
  sourceSpan e @?= Just (SrcSpan (SrcLoc 0 1 1) (SrcLoc 12 3 2))
