module Main (main) where

import qualified CodeActionSpec
import qualified EditSpec
import qualified ExactPrintSpec
import qualified ParserSpec
import qualified QQSpec
import qualified RFCPrintSpec
import qualified TextEditSpec
import Test.Tasty

main :: IO ()
main =
  defaultMain $
    testGroup
      "nix-lang"
      [ ParserSpec.tests,
        ExactPrintSpec.tests,
        RFCPrintSpec.tests,
        EditSpec.tests,
        TextEditSpec.tests,
        CodeActionSpec.tests,
        QQSpec.tests
      ]
