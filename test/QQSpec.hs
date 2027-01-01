{-# LANGUAGE QuasiQuotes #-}

module QQSpec (tests) where

import Data.Text (Text)
import qualified Data.Text as T
import Lens.Micro (set, (^?))
import Nix.Lang.Edit (attr, int, string)
import Nix.Lang.ExactPrint (exactPrint, sourceSpan)
import Nix.Lang.QQ
import Nix.Lang.RFCPrint (formatExpr)
import qualified Nix.Lang.Types.Ps as Ps
import Nix.Lang.Types.Syn
import Test.Tasty
import Test.Tasty.HUnit

devShell :: [Text] -> Expr
devShell names = [nixQQ| pkgs.mkShell { packages = %%(packages); } |]
  where
    packages = mkList [mkVarPath "pkgs" [name] | name <- names]

formatsTo :: Expr -> [Text] -> Assertion
formatsTo e expected = formatExpr e @?= T.intercalate "\n" expected

tests :: TestTree
tests =
  testGroup
    "quasiquoters"
    [ testCase "builds expressions" $
        [nixQQ| let x = 1; in x |] `formatsTo` ["let", "  x = 1;", "in", "x"],
      testCase "splices expressions" $ do
        let value = mkInt 233
        [nixQQ| { x = %%(value); } |] `formatsTo` ["{", "  x = 233;", "}"],
      testCase "splices integers" $ do
        let value = 233 :: Integer
        [nixQQ| { x = %%(value); } |] `formatsTo` ["{", "  x = 233;", "}"],
      testCase "splices text as a string" $ do
        let value = "hello" :: Text
        [nixQQ| %%(value) |] `formatsTo` ["\"hello\""],
      testCase "splices a Haskell string as a string" $ do
        let value = "hello" :: String
        [nixQQ| %%(value) |] `formatsTo` ["\"hello\""],
      testCase "splices numbers of other types" $ do
        let (n, d) = (3 :: Int, 1.5 :: Double)
        [nixQQ| [ %%(n) %%(d) ] |] `formatsTo` ["[", "  3", "  1.5", "]"],
      testCase "splices booleans" $ do
        let yes = True
        [nixQQ| %%(yes) |] `formatsTo` ["true"],
      testCase "splices several values" $ do
        let (a, b) = (mkInt 1, mkInt 2)
        [nixQQ| { a = %%(a); b = %%( b ); } |] `formatsTo` ["{", "  a = 1;", "  b = 2;", "}"],
      testCase "splices qualified names and names with primes" $ do
        let x' = mkText ")"
        [nixQQ| [ %%(x') %%(T.empty) ] |] `formatsTo` ["[", "  \")\"", "  \"\"", "]"],
      testCase "leaves other percent signs alone" $
        [nixQQ| "% %%s %%" |] `formatsTo` ["\"% %%s %%\""],
      testCase "splices into interpolations" $ do
        let b = mkVar "b"
        [nixQQ| "a${%%(b)}c" |] `formatsTo` ["\"a${b}c\""],
      testCase "names in the code do not clash with splices" $ do
        let two = mkInt 2
        [nixQQ| let __antiquote0 = 1; in [ __antiquote0 %%(two) ] |]
          `formatsTo` ["let", "  __antiquote0 = 1;", "in", "[", "  __antiquote0", "  2", "]"],
      testCase "dev shell" $ do
        let shell = devShell ["ghc", "cabal-install"]
        [nixQQ|
          let pkgs = import <nixpkgs> {}; in
            %%(shell)
        |]
          `formatsTo` [ "let",
                        "  pkgs = import <nixpkgs> { };",
                        "in",
                        "pkgs.mkShell {",
                        "  packages = [",
                        "    pkgs.ghc",
                        "    pkgs.cabal-install",
                        "  ];",
                        "}"
                      ],
      testCase "indented strings follow the indentation of the output" $
        [nixQQ|
          {
            script = ''
              echo hi
                nested
            '';
          }
        |]
          `formatsTo` ["{", "  script = ''", "    echo hi", "      nested", "  '';", "}"],
      testCase "parsed code prints as written" $
        exactPrint ([nixParsedQQ| let x = 1; in x |] :: Ps.Expr) @?= "let x = 1; in x",
      testCase "parsed code is unindented and can be edited" $ do
        let e =
              [nixParsedQQ|
                {
                  a = 1;
                  b = 2;
                }
              |]
        exactPrint (set (attr ["b"] . int) 20 e) @?= "{\n  a = 1;\n  b = 20;\n}",
      testCase "lines inside a double-quoted string are not unindented" $ do
        let e =
              [nixParsedQQ|
                {
                  x = "a
                    b";
                }
              |]
        e ^? attr ["x"] . string @?= Just ("a\n" <> T.replicate 20 " " <> "b")
        exactPrint e @?= "{\n  x = \"a\n" <> T.replicate 20 " " <> "b\";\n}",
      testCase "parsed code has no source spans" $
        sourceSpan ([nixParsedQQ| { a = 1; } |] :: Ps.Expr) @?= Nothing
    ]
