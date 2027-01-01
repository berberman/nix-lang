# nix-lang

`nix-lang` parses, edits and prints Nix code in Haskell.

- Parsed files reprint byte for byte, preserving whitespace and comments
- Modify a syntax tree with lenses and traversals (microlens) and print only the diff: untouched code stays as-is, and inserted code matches surrounding layout, spacing, and parentheses.
- Generate expressions from scratch in a style close to [nixfmt](https://github.com/NixOS/nixfmt) (RFC 166), or reformat existing code without dropping comments.

The syntax tree follows the
[Trees that Grow](https://gitlab.haskell.org/ghc/ghc/-/wikis/implementing-trees-that-grow/trees-that-grow-guidance)
pattern: one tree type, used with annotations from the parser (`Ps`) or without
them (`Syn`).

## Editing

```haskell
{-# LANGUAGE OverloadedStrings #-}

import qualified Data.Text.IO as T
import Lens.Micro
import Nix.Lang.Edit
import Nix.Lang.ExactPrint (exactPrint)
import Nix.Lang.Parser (parseFile)
import Nix.Lang.Types.Syn (mkText, mkVar)

main :: IO ()
main = do
  src <- T.readFile "default.nix"
  file <- either (fail . show) pure (parseFile "default.nix" src)
  let drv = root . lamBody . appArgument
  T.putStr . exactPrint $
    file
      & drv %~ setAttr ["version"] (mkText "2.0")
      & drv . attr ["buildInputs"] %~ appendElement (mkVar "zlib")
```

```diff
 { stdenv, openssl, zlib }:

 stdenv.mkDerivation {
   pname = "hello";
-  version = "1.0"; # keep me
+  version = "2.0"; # keep me
   buildInputs = [
     openssl
+    zlib
   ];
 }
```

Code to put in can be built with `Nix.Lang.Types.Syn`, as here, and is then
laid out by the formatter. It can also be parsed code, which keeps its layout
and comments: code moved from elsewhere in the tree, or parsed from another
text and passed through `forgetSpans`.

## Formatting

```haskell
import Nix.Lang.RFCPrint (formatExpr)
import Nix.Lang.Types.Syn

formatExpr (mkSet [mkBinding "packages" (mkList [mkVar "ghc", mkVar "cabal-install"])])
-- {
--   packages = [
--     ghc
--     cabal-install
--   ];
-- }
```

Attribute names are quoted where they need to be, and strings are escaped.
For a generated file, `formatFile` puts comment lines at the top and ends with
a line break:

```haskell
formatFile ["This file was generated, do not edit."] (mkLam (mkFormals ["fetchurl"]) (mkSet []))
-- # This file was generated, do not edit.
-- {
--   fetchurl,
-- }:
-- { }
```

## Quasiquoters

`Nix.Lang.QQ` checks Nix code at compile time. `nixQQ` builds an expression
and splices in Haskell variables with `%%(name)`; `nixParsedQQ` gives parsed
code to edit.

```haskell
shell :: [Text] -> Expr
shell names = [nixQQ| pkgs.mkShell { packages = %%(packages); } |]
  where
    packages = mkList [mkVarPath "pkgs" [name] | name <- names]
```

Only variables can be spliced, so no Haskell parser is needed: bind an
expression with `let` or `where` first.

## Unsupported syntax

`nix-lang` parses all of nixpkgs, but rejects some valid Nix:

- the legacy `let { x = 233; body = x; }`;
- chained `?`, such as `a ? b ? c`;
- `!` right after an operator that binds more tightly, such as `1 + !a` or
  `-!a`.

It also accepts `inherit ${x};`, which Nix rejects, and the pipe operators
`|>` and `<|`, which Nix only allows with the experimental feature
`pipe-operators`.
