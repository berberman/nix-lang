module EditSpec (tests) where

import Data.Text (Text)
import Lens.Micro (cosmosOf, filtered, has, over, set, toListOf, transformOf, traverseOf, (^.), (^?))
import Nix.Lang.Annotation (SrcLoc (..), SrcSpan (..))
import Nix.Lang.Edit
import Nix.Lang.ExactPrint (exactPrint, forgetSpans, leadingTrivia, sourceSpan)
import Nix.Lang.Parser (parseErrorMessage, parseFile)
import Nix.Lang.Types
import Nix.Lang.Types.Ps
import qualified Nix.Lang.Types.Syn as Syn
import Test.Tasty
import Test.Tasty.HUnit
import Util

tests :: TestTree
tests =
  testGroup
    "edit"
    [ testGroup "focusing" focusing,
      testGroup "replacing" replacing,
      testGroup "attributes" attributes,
      testGroup "bindings" bindingEdits,
      testGroup "lists" listEdits,
      testGroup "inherit" inheritEdits,
      testGroup "function arguments" formalEdits,
      testGroup "deleting anywhere" deleting,
      testGroup "layout" layoutEdits,
      testGroup "finding code by position" positions,
      nixpkgsFromSyn
    ]

-- | Edit parsed code and compare the printed result.
edits :: String -> (Expr -> Expr) -> [Text] -> [Text] -> TestTree
edits name f input expected = testCase name $ exactPrint (f (parsed (src input))) @?= src expected

-- | Code parsed from another text, to be put into a tree: it must forget
-- where it came from.
code :: Text -> Expr
code = forgetSpans . parsed

focusing :: [TestTree]
focusing =
  [ testCase "attributes are found however they are spelled" $ do
      let e = parsed "{ a.b = 1; a = { c = 2; }; \"a\".d = rec { e = 3; }; }"
      toListOf (attr ["a", "b"] . int) e @?= [1]
      toListOf (attr ["a", "c"] . int) e @?= [2]
      toListOf (attr ["a", "d", "e"] . int) e @?= [3]
      has (attr ["a", "x"]) e @?= False,
    testCase "attributes of a let" $
      toListOf (attr ["x"] . int) (parsed "let x = 1; in x") @?= [1],
    testCase "paths do not go into a let inside" $
      toListOf (attr ["a", "b"] . int) (parsed "{ a = let b = 1; in 2; }") @?= [],
    testCase "subexpressions" $ do
      let e = parsed "let f = {a, b}: a + b; in f { a = 1; b = 2; }"
      toListOf (letBody . appArgument . bindings . bindingValue . int) e @?= [1, 2]
      toSyn e ^? letBody . appFunction @?= Just (Syn.mkVar "f"),
    testCase "by position" $ do
      let e = parsed "{ a = [ 1 2 3 ]; b = 4; }"
      toListOf (bindingAt 1 . bindingValue . int) e @?= [4]
      toListOf (attr ["a"] . elementAt 2 . int) e @?= [3]
      has (elementAt 3) (parsed "[ 1 2 3 ]") @?= False,
    testCase "every expression inside" $
      toListOf (cosmosOf children . int) (parsed "[ 1 { a = 2; } \"${toString 3}\" ]") @?= [1, 2, 3],
    testCase "every expression, from the leaves up" $
      exactPrint (transformOf children (over int (* 2)) (parsed "[ 1 { a = 2; } \"${toString 3}\" ]"))
        @?= "[ 2 { a = 4; } \"${toString 6}\" ]"
  ]

replacing :: [TestTree]
replacing =
  [ edits
      "unrelated layout is kept"
      (set (letBody . appArgument . attr ["a"] . int) 233)
      ["let", "  f = {a, b}: a + b;", "  g = [", "    1", "    2", "  ];", "in", "  f { a = 1; b = 2; }"]
      ["let", "  f = {a, b}: a + b;", "  g = [", "    1", "    2", "  ];", "in", "  f { a = 233; b = 2; }"],
    edits
      "the whole expression"
      (replace id (code (src ["{", "  a = 2;", "  b = [", "    3", "    4", "  ];", "}"])))
      ["# keep", "{", "  a = 1;", "}"]
      ["# keep", "{", "  a = 2;", "  b = [", "    3", "    4", "  ];", "}"],
    edits
      "a list element with an application"
      (replace (letBody . elements . filtered (has literal)) (Syn.mkApp (Syn.mkVar "value") (Syn.mkInt 20)))
      ["let", "  value = 1;", "in", "  [ value 2 ]"]
      ["let", "  value = 1;", "in", "  [ value (value 20) ]"],
    edits
      "a list element"
      (set (elements . filtered (has (int . filtered (== 2))) . int) 200)
      ["[", "  1", "  2", "  3", "]"]
      ["[", "  1", "  200", "  3", "]"],
    edits
      "a value with an expression"
      (replace (attr ["services", "nginx", "enable"]) Syn.mkTrue)
      ["{", "  services.nginx.enable = false; # comment", "}"]
      ["{", "  services.nginx.enable = true; # comment", "}"],
    edits
      "a value with multi-line code"
      (replace (attr ["b", "a"]) (Syn.mkList [Syn.mkInt 1, Syn.mkInt 2]))
      ["{", "  b = {", "    a = 1;", "  };", "}"]
      ["{", "  b = {", "    a = [", "      1", "      2", "    ];", "  };", "}"],
    edits
      "the comments in front are kept"
      (replace (elements . filtered (has int)) (code "/* new */ x"))
      ["[", "  # old", "  1", "]"]
      ["[", "  # old", "  x", "]"],
    edits
      "a string"
      (set (attr ["version"] . string) "2.0")
      ["{", "  version = \"1.0\";", "}"]
      ["{", "  version = \"2.0\";", "}"],
    edits
      "a function argument with built argument names"
      (replace lamPat (Syn.mkFormals ["a", "b"]))
      ["x: x"]
      ["{", "  a,", "  b,", "}: x"],
    edits
      "a function argument with a name"
      (replace lamPat (Syn.mkVarPat "y"))
      ["{ a, b }:", "{ inherit a; }"]
      ["y:", "{ inherit a; }"]
  ]

attributes :: [TestTree]
attributes =
  [ edits
      "set an existing attribute"
      (setAttr ["a", "b"] (Syn.mkInt 2))
      ["{", "  a.b = 1;", "}"]
      ["{", "  a.b = 2;", "}"],
    edits
      "add an attribute"
      (setAttr ["c"] (Syn.mkInt 3))
      ["{", "  a = 1; # one", "  b = 2;", "}"]
      ["{", "  a = 1; # one", "  b = 2;", "  c = 3;", "}"],
    edits
      "add an attribute to a nested set"
      (setAttr ["a", "b", "c"] (Syn.mkInt 1))
      ["{", "  a = {", "    x = 0;", "  };", "}"]
      ["{", "  a = {", "    x = 0;", "    b.c = 1;", "  };", "}"],
    edits
      "add an attribute to an empty set"
      (setAttr ["a"] (Syn.mkInt 1))
      ["{}"]
      ["{ a = 1; }"],
    edits
      "add an attribute to an empty multi-line set"
      (setAttr ["a"] (Syn.mkInt 1))
      ["{", "}"]
      ["{", "  a = 1;", "}"],
    edits
      "add an attribute to a set on one line"
      (setAttr ["c"] (Syn.mkInt 3))
      ["{ a = 1; b = 2; }"]
      ["{ a = 1; b = 2; c = 3; }"],
    edits
      "set an attribute of a let"
      (setAttr ["x"] (Syn.mkInt 2))
      ["let x = 1; in x"]
      ["let x = 2; in x"],
    edits
      "set an inherited attribute"
      (setAttr ["a"] (Syn.mkInt 2))
      ["{ inherit a; }"]
      ["{ a = 2; }"],
    edits
      "set one of several inherited attributes"
      (setAttr ["a"] (Syn.mkInt 2))
      ["{", "  inherit a b;", "}"]
      ["{", "  inherit b;", "  a = 2;", "}"],
    edits
      "set an attribute defined by its attributes"
      (setAttr ["a"] (Syn.mkInt 3))
      ["{", "  a.b = 1;", "  c = 0;", "  a.c = 2;", "}"]
      ["{", "  a = 3;", "  c = 0;", "}"],
    edits
      "add an attribute next to one with the same prefix"
      (setAttr ["a", "c"] (Syn.mkInt 2))
      ["{ a.b = 1; }"]
      ["{ a.b = 1; a.c = 2; }"],
    edits
      "an attribute inside something other than a set is not set"
      (setAttr ["a", "b"] (Syn.mkInt 2))
      ["{ a = 1; }"]
      ["{ a = 1; }"],
    edits
      "an attribute inside an inherited one is not set"
      (setAttr ["a", "b"] (Syn.mkInt 2))
      ["{ inherit a; }"]
      ["{ inherit a; }"],
    edits
      "an attribute is not set through a let"
      (setAttr ["a", "b"] (Syn.mkInt 3))
      ["{ a = let b = 1; in { b = 2; }; }"]
      ["{ a = let b = 1; in { b = 2; }; }"],
    edits
      "an attribute of something other than a set is not set"
      (setAttr ["a"] (Syn.mkInt 1))
      ["f x"]
      ["f x"],
    edits
      "remove an attribute"
      (removeAttr ["b"])
      ["{", "  a = 1;", "  # about b", "  b = 2;", "  c = 3;", "}"]
      ["{", "  a = 1;", "  c = 3;", "}"],
    edits
      "remove the last attribute"
      (removeAttr ["c"])
      ["{", "  a = 1;", "  c = 3; # three", "  # end", "}"]
      ["{", "  a = 1;", "  # end", "}"],
    edits
      "remove a nested attribute"
      (removeAttr ["a", "b"])
      ["{", "  a.b = 1;", "  a.c = 2;", "  x = { a.b = 3; };", "}"]
      ["{", "  a.c = 2;", "  x = { a.b = 3; };", "}"],
    edits
      "remove an inherited attribute"
      (removeAttr ["b"])
      ["{", "  inherit a b c;", "  inherit b;", "}"]
      ["{", "  inherit a c;", "}"],
    edits
      "an attribute is not removed through a let"
      (removeAttr ["a", "b"])
      ["{ a = let b = 1; in b; }"]
      ["{ a = let b = 1; in b; }"]
  ]

bindingEdits :: [TestTree]
bindingEdits =
  [ edits
      "insert into a let"
      (insertBinding 1 (Syn.mkBinding "b" (Syn.mkInt 2)))
      ["let", "  a = 1;", "in", "  a"]
      ["let", "  a = 1;", "  b = 2;", "in", "  a"],
    edits
      "insert into a set"
      (insertBinding 1 (Syn.mkBinding "b" (Syn.mkInt 2)))
      ["{", "  a = 1;", "  c = 3;", "}"]
      ["{", "  a = 1;", "  b = 2;", "  c = 3;", "}"],
    edits
      "insert after a comment on the same line"
      (insertBinding 1 (Syn.mkBinding "b" (Syn.mkInt 2)))
      ["{", "  a = 1; # one", "  # three", "  c = 3;", "}"]
      ["{", "  a = 1; # one", "  b = 2;", "  # three", "  c = 3;", "}"],
    edits
      "insert an inherit first"
      (insertBinding 0 (Syn.mkInheritFrom (Syn.mkVar "pkgs") ["lib"]))
      ["{", "  a = 1;", "}"]
      ["{", "  inherit (pkgs) lib;", "  a = 1;", "}"],
    edits
      "append a multi-line binding"
      (appendBinding (Syn.mkBinding "b" (Syn.mkSet [Syn.mkBinding "c" (Syn.mkInt 1)])))
      ["{", "    a = 1;", "}"]
      ["{", "    a = 1;", "    b = {", "      c = 1;", "    };", "}"],
    edits
      "delete a binding"
      (deleteBinding 0)
      ["let", "  # a", "  a = 1;", "  b = 2;", "in", "  b"]
      ["let", "  b = 2;", "in", "  b"]
  ]

listEdits :: [TestTree]
listEdits =
  [ edits "append to a list" (appendElement (Syn.mkInt 3)) ["[", "  1", "  2", "]"] ["[", "  1", "  2", "  3", "]"],
    edits "insert into a list on one line" (insertElement 0 (Syn.mkInt 0)) ["[ 1 2 ]"] ["[ 0 1 2 ]"],
    edits "append to an empty list" (appendElement (Syn.mkInt 1)) ["[]"] ["[ 1 ]"],
    edits "delete from a list" (deleteElement 1) ["[", "  1", "  2 # two", "  3", "]"] ["[", "  1", "  3", "]"],
    edits "delete from a list on one line" (deleteElement 0) ["[ 1 2 ]"] ["[ 2 ]"],
    edits "move an element" (\e -> maybe e (`appendElement` deleteElement 0 e) (e ^? elementAt 0)) ["[ 1 2 ]"] ["[ 2 1 ]"]
  ]

inheritEdits :: [TestTree]
inheritEdits =
  [ edits
      "change the scope"
      (replace (bindings . inheritScope) (Syn.mkVar "scope"))
      ["{", "  inherit (pkgs) lib;", "}"]
      ["{", "  inherit (scope) lib;", "}"],
    edits
      "rename an inherited name"
      (set (bindings . bindingKeys . keyName . filtered (== "old")) "new")
      ["{", "  inherit (pkgs) old other;", "}"]
      ["{", "  inherit (pkgs) new other;", "}"],
    edits
      "insert an inherited name"
      (over bindings (insertInherited 1 "b"))
      ["{", "  inherit (pkgs) a c;", "}"]
      ["{", "  inherit (pkgs) a b c;", "}"],
    edits
      "insert into a multi-line inherit"
      (over bindings (insertInherited 2 "c"))
      ["{", "  inherit (pkgs)", "    a", "    b", "    ;", "}"]
      ["{", "  inherit (pkgs)", "    a", "    b", "    c", "    ;", "}"]
  ]

-- | Comments and line endings around the items that are added and deleted.
layoutEdits :: [TestTree]
layoutEdits =
  [ edits
      "a comment after the element before the deleted one stays"
      (deleteElement 1)
      ["[ 1 # keep", "  2 ]"]
      ["[ 1 # keep", "]"],
    edits
      "the comments in front of a deleted element go with it"
      (deleteElement 1)
      ["[ 1 /* two */ 2 3 ]"]
      ["[ 1 3 ]"],
    edits
      "an element after the deleted one on its line takes its place"
      (deleteElement 1)
      ["[", "  1", "  # two", "  2 3", "]"]
      ["[", "  1", "  3", "]"],
    edits
      "the comments after a deleted element on its line go with it"
      (deleteElement 1)
      ["[", "  1 # one", "  2 # two", "  3", "]"]
      ["[", "  1 # one", "  3", "]"],
    edits
      "delete from a file with CRLF line endings"
      (deleteBinding 1)
      ["{\r", "  a = 1;\r", "  b = 2;\r", "}"]
      ["{\r", "  a = 1;\r", "}"],
    edits
      "delete the first binding from a file with CRLF line endings"
      (deleteBinding 0)
      ["{\r", "  a = 1;\r", "  b = 2;\r", "}"]
      ["{\r", "  b = 2;\r", "}"],
    edits
      "insert into a file with CRLF line endings"
      (appendBinding (Syn.mkBinding "b" (Syn.mkInt 2)))
      ["{\r", "  a = 1;\r", "}"]
      ["{\r", "  a = 1;\r", "  b = 2;\r", "}"],
    edits
      "insert before a binding in a file with CRLF line endings"
      (insertBinding 0 (Syn.mkBinding "a" (Syn.mkInt 1)))
      ["{\r", "  b = 2;\r", "}"]
      ["{\r", "  a = 1;\r", "  b = 2;\r", "}"]
  ]

formalEdits :: [TestTree]
formalEdits =
  [ testCase "insert arguments anywhere" $ do
      let insertAt i x = exactPrint . over lamPat (insertFormal i (Syn.mkFormal x Nothing)) . parsed
      insertAt 0 "a" "{ b, c }: b" @?= "{ a, b, c }: b"
      insertAt 1 "b" "{\n  a,\n  c,\n}:\na" @?= "{\n  a,\n  b,\n  c,\n}:\na"
      insertAt 1 "b" "{ a\n, c\n}:\na" @?= "{ a\n, b\n, c\n}:\na"
      insertAt 0 "a" "{\n  # first\n  b,\n}:\nb" @?= "{\n  a,\n  # first\n  b,\n}:\nb"
      insertAt 1 "x" "{ a, # about a\n  b }: a" @?= "{ a, # about a\n  x,\n  b }: a"
      exactPrint (over lamPat (appendFormal (Syn.mkFormal "b" (Just (Syn.mkInt 1)))) (parsed "{ a }: a"))
        @?= "{ a, b ? 1 }: a"
      fromSyn (Syn.mkFormal "b" Nothing) ^. leadingTrivia @?= []
  ]

deleting :: [TestTree]
deleting =
  [ testCase "delete list elements" $
      exactPrint <$> deleteWhere @Expr (has (int . filtered (== 2))) (parsed "[ 1 2 3 ]") @?= Just "[ 1 3 ]",
    testCase "delete inherited names" $
      exactPrint <$> deleteWhere @AttrKey (has (keyName . filtered (== "b"))) (parsed "{ inherit a b; inherit (x) b; }")
        @?= Just "{ inherit a; }",
    testCase "delete several arguments" $
      exactPrint <$> deleteWhere @Formal (has (formalName . filtered (`elem` ["a", "b"]))) (parsed "{ a, b, c }: 0")
        @?= Just "{ c }: 0",
    testCase "delete nothing" $ do
      exactPrint <$> deleteWhere @Binding (const False) (parsed "{ a = 1; }") @?= Nothing
      exactPrint <$> deleteWhere @AttrKey (const False) (parsed "{ inherit; }") @?= Nothing
      exactPrint <$> deleteWhere @AttrKey (has (keyName . filtered (== "a"))) (parsed "{ inherit a; inherit; }") @?= Just "{ inherit; }"
  ]

positions :: [TestTree]
positions =
  [ testCase "a cursor between two nodes is on the second" $ do
      toSynBinding <$> toListOf (enclosing (Range 5 5)) (parsedFile "{a=1;b=2;}") @?= [Syn.mkBinding "b" (Syn.mkInt 2)]
      fmap (locOffset . spanStart) . sourceSpan <$> toListOf (enclosing @StringPart (Range 5 5)) (parsedFile "\"${a}${b}\"") @?= [Just 5],
    testCase "code from fromSyn covers nothing" $
      sourceSpan (fromSyn (Syn.mkVar "x")) @?= Nothing,
    testCase "spans of reordered code" $ do
      let f = parsedFile "f x"
          swapped = over root (\case NixApp a g x -> NixApp a x g; e -> e) f
      sourceSpan (fileExpr swapped) @?= sourceSpan (fileExpr f)
      has (enclosing @Expr (Range 0 0)) swapped @?= True,
    testCase "positions still apply after an edit elsewhere" $ do
      let f = parsedFile "{\n  a = 1;\n  b = 2;\n}"
          cursor = Range 16 16
          f' = traverseOf root (deleteWhere @Binding (has (bindingKeys . keyName . filtered (== "a")))) f
      fmap toSynBinding . (^? enclosing cursor) <$> f' @?= Just (Just (Syn.mkBinding "b" (Syn.mkInt 2)))
  ]

-- | Every twentieth file of nixpkgs can be brought back with 'fromSyn'.
nixpkgsFromSyn :: TestTree
nixpkgsFromSyn = nixpkgsTest "nixpkgs code can be brought back with fromSyn (if found)" everyTwentieth $ \f input ->
  case parseFile f input of
    Left err -> Just ("does not parse\n" <> parseErrorMessage err)
    Right file
      | sameCode (toSyn (fromSyn s)) s -> Nothing
      | otherwise -> Just "fromSyn gives different code"
      where
        s = toSyn (fileExpr file)
