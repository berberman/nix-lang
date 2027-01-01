module TextEditSpec (tests) where

import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Lens.Micro (filtered, has, over, transformOf, (^?))
import Nix.Lang.Annotation (SrcLoc (..), SrcSpan (..))
import Nix.Lang.Edit
import Nix.Lang.ExactPrint (exactPrint)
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
    "text edits"
    [ testGroup
        "edits"
        [ testCase "an unchanged file needs none" $
            let f = parsedFile "{ a = 1; }" in textEdits f f @?= [],
          testCase "only what changed is replaced" $ do
            let f = parsedFile "{\n  a = 1;\n  b = [ 2 3 4 ];\n}"
            textEdits f (over (root . attr ["b"] . elements . int . filtered (/= 3)) (* 10) f)
              @?= [ TextEdit (SrcSpan (SrcLoc 20 3 10) (SrcLoc 20 3 10)) "0",
                    TextEdit (SrcSpan (SrcLoc 24 3 14) (SrcLoc 24 3 14)) "0"
                  ],
          testCase "an edit inside repeated prefix operators" $ do
            let source = "!!1"
                f = parsedFile source
            applyTextEdits (textEdits f (over (root . children . children . int) (+ 1) f)) source @?= "!!2",
          testCase "removing parentheses deletes two characters" $ do
            let f = parsedFile "{ a = (f x); }"
            textEdits f (modify (root . attr ["a"]) (\e -> fromMaybe e (e ^? parenthesized)) f)
              @?= [ TextEdit (SrcSpan (SrcLoc 6 1 7) (SrcLoc 7 1 8)) "",
                    TextEdit (SrcSpan (SrcLoc 10 1 11) (SrcLoc 11 1 12)) ""
                  ],
          testCase "moved code is replaced" $ do
            let reverseList = over root (\case NixList a xs -> NixList a (reverse xs); e -> e)
            mapM_
              ( \source -> do
                  let f = parsedFile source
                  applyTextEdits (textEdits f (reverseList f)) source @?= exactPrint (reverseList f)
              )
              ["[ 1 2 ]", "[\n  # one\n  1\n  2 # two\n]\n"],
          nixpkgsTextEdits
        ],
      testGroup
        "positions"
        [ testCase "UTF-16 columns" $ do
            let source = "{ a = \"😀\"; b = 1; }"
                f = parsedFile source
            fromUtf16Position source (0, 12) @?= Just 11
            toUtf16Position source (SrcLoc 11 1 12) @?= (0, 12)
            fromUtf16Position source (0, 100) @?= Just (T.length source)
            fromUtf16Position source (1, 0) @?= Nothing
            toSynBinding <$> f ^? enclosing (Range 11 11) @?= Just (Syn.mkBinding "b" (Syn.mkInt 1))
            [toUtf16Position source (spanStart (editSpan e)) | e <- textEdits f (over (root . attr ["b"] . int) (+ 1) f)] @?= [(0, 16)],
          testCase "lines" $ do
            let source = "[\n  1\n  2\n]"
            fromUtf16Position source (2, 2) @?= Just 8
            toUtf16Position source (SrcLoc 8 3 3) @?= (2, 2)
            fromUtf16Position "a\r\nb" (0, 5) @?= Just 1
        ]
    ]

-- | Edit every twentieth file of nixpkgs: bump every integer, add an
-- argument to every argument set, and delete every binding of @meta@. The
-- text edits must give the printed result, and the result must parse back
-- to the edited tree.
nixpkgsTextEdits :: TestTree
nixpkgsTextEdits = nixpkgsTest "nixpkgs (if found)" everyTwentieth $ \f source -> case parseFile f source of
  Left err -> Just ("does not parse\n" <> parseErrorMessage err)
  Right file
    | not (null (textEdits file file)) -> Just "edits for an unchanged file"
    | applyTextEdits (textEdits file file') source /= printed -> Just "edits do not give the result"
    | otherwise -> case parseFile f printed of
        Left err -> Just ("result does not parse\n" <> parseErrorMessage err)
        Right reparsed
          | not (sameCode (toSyn (fileExpr reparsed)) (toSyn (fileExpr file'))) -> Just "result is different code"
          | otherwise -> Nothing
    where
      file' = over root edit file
      printed = exactPrint file'
  where
    edit e =
      let e' = transformOf children (over int (+ 1) . over lamPat (appendFormal (Syn.mkFormal "added" Nothing))) e
          e'' = fromMaybe e' (deleteWhere @Binding (has (bindingKeys . keyName . filtered (== "meta"))) e')
       in fromMaybe e'' (deleteWhere @Formal (has (formalName . filtered (== "lib"))) e'')
