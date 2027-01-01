{-# LANGUAGE TemplateHaskell #-}

-- | Quasiquoters for Nix code, checked at compile time.
--
-- 'nixQQ' builds expressions to be printed with "Nix.Lang.RFCPrint", and
-- splices in Haskell variables with @%%(name)@:
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- > {-# LANGUAGE QuasiQuotes #-}
-- >
-- > import Data.Text (Text)
-- > import Nix.Lang.QQ (nixQQ)
-- > import Nix.Lang.RFCPrint (formatExpr)
-- > import Nix.Lang.Types.Syn
-- >
-- > shell :: [Text] -> Expr
-- > shell names = [nixQQ| pkgs.mkShell { packages = %%(packages); } |]
-- >   where
-- >     packages = mkList [mkVarPath "pkgs" [name] | name <- names]
--
-- Only a variable can be spliced, possibly qualified (@%%(Config.packages)@),
-- so that no Haskell parser is needed: bind an expression with @let@ or
-- @where@ first.
--
-- 'nixParsedQQ' gives parsed code, to be edited with "Nix.Lang.Edit" and
-- printed with "Nix.Lang.ExactPrint".
module Nix.Lang.QQ
  ( nixQQ,
    ToNixExpr (..),
    nixParsedQQ,
  )
where

import Data.Char (isAlphaNum, isLower, isSpace, isUpper)
import Data.Data (Data, cast, gmapQ)
import Data.List (dropWhileEnd, intercalate, isInfixOf)
import Data.Text (Text)
import qualified Data.Text as T
import Language.Haskell.TH
import Language.Haskell.TH.Quote
import Lens.Micro (cosmosOf, toListOf)
import Nix.Lang.Annotation (AnnString (..), SrcLoc (..), SrcSpan (..), Tok (..))
import Nix.Lang.ExactPrint (forgetSpans)
import Nix.Lang.Parser (parseErrorMessage, parseExpr)
import Nix.Lang.Types
import Nix.Lang.Types.Ps (toSyn)
import Nix.Lang.Types.Ps qualified as Ps
import qualified Nix.Lang.Types.Syn as Syn

-- | Haskell values that can be spliced into 'nixQQ'.
class ToNixExpr a where
  toNixExpr :: a -> Syn.Expr

instance ToNixExpr (NixExpr Syn.Syn) where
  toNixExpr = id

instance ToNixExpr Integer where
  toNixExpr = Syn.mkInt

instance ToNixExpr Int where
  toNixExpr = Syn.mkInt . fromIntegral

instance ToNixExpr Double where
  toNixExpr = Syn.mkFloat

instance ToNixExpr Bool where
  toNixExpr = Syn.mkBool

-- | A string, not a variable.
instance ToNixExpr Text where
  toNixExpr = Syn.mkText

-- | A string, not a variable.
instance ToNixExpr String where
  toNixExpr = Syn.mkText . T.pack

-- | A Nix expression, as a 'Syn.Expr'.
--
-- @%%(x)@ splices in the Haskell variable @x@, of any type with a
-- 'ToNixExpr' instance, where a Nix expression is expected.
nixQQ :: QuasiQuoter
nixQQ = expressionOnly "nixQQ" $ \input -> do
  (code, antiquotes) <- either fail pure (extractAntiquotes input)
  e <- either (fail . parseErrorMessage) (pure . toSyn) (parseExpr (T.pack code))
  let used = [name | NixVar () name <- toListOf (cosmosOf children) e]
  case [src | (name, src) <- antiquotes, name `notElem` used] of
    [] -> pure ()
    src : _ -> fail ("nixQQ: %%(" <> src <> ") is not where an expression is expected")
  let splice :: (Data b) => b -> Maybe ExpQ
      splice x
        | Just t <- cast x = Just (liftText t)
        | Just (NixVar () name :: Syn.Expr) <- cast x,
          Just h <- lookup name antiquotes =
            Just [|toNixExpr $(varE (mkName h))|]
        | otherwise = Nothing
  dataToExpQ splice e

-- | A parsed Nix expression, as a 'Nix.Lang.Types.Ps.Expr'. The code is
-- unindented first, so that it prints as it would at the start of a file,
-- and it has no source spans, since it is meant to be put into other code
-- (see 'Nix.Lang.ExactPrint.forgetSpans').
nixParsedQQ :: QuasiQuoter
nixParsedQQ = expressionOnly "nixParsedQQ" $ \input -> do
  -- Lines that start inside a double-quoted string are part of its text.
  strings <- either (fail . parseErrorMessage) (pure . doubleQuoted) (parseExpr (T.pack input))
  case parseExpr (T.pack (unindent strings input)) of
    Left err -> fail (parseErrorMessage err)
    Right e -> dataToExpQ (fmap liftText . cast) (forgetSpans e)

expressionOnly :: String -> (String -> ExpQ) -> QuasiQuoter
expressionOnly name quote =
  QuasiQuoter
    { quoteExp = quote,
      quotePat = unsupported "patterns",
      quoteType = unsupported "types",
      quoteDec = unsupported "declarations"
    }
  where
    unsupported :: String -> String -> Q a
    unsupported what _ = fail (name <> " cannot be used for " <> what)

liftText :: Text -> ExpQ
liftText t = [|T.pack $(litE (stringL (T.unpack t)))|]

-- | Replace each @%%(name)@ with a fresh variable name, and return the
-- Haskell name for each.
extractAntiquotes :: String -> Either String (String, [(Text, String)])
extractAntiquotes input = go (0 :: Int) input
  where
    prefix = until (not . (`isInfixOf` input)) (<> "_") "__antiquote"
    go n = \case
      [] -> Right ([], [])
      '%' : '%' : '(' : rest -> case break (== ')') rest of
        (inside, ')' : rest')
          | isHaskellVariable (trim inside) -> do
              let name = prefix <> show n
              (code, antiquotes) <- go (n + 1) rest'
              Right (name <> code, (T.pack name, trim inside) : antiquotes)
          | otherwise ->
              Left ("nixQQ: %%(" <> inside <> ") is not a Haskell variable; bind it with let or where, and splice the variable")
        _ -> Left "nixQQ: unterminated %%("
      c : rest -> do
        (code, antiquotes) <- go n rest
        Right (c : code, antiquotes)
    trim = dropWhileEnd isSpace . dropWhile isSpace

-- | A Haskell variable, possibly qualified, such as @x'@ or @M.x@.
isHaskellVariable :: String -> Bool
isHaskellVariable s = case T.splitOn "." (T.pack s) of
  parts -> all moduleName (init parts) && variable (last parts)
  where
    moduleName m = case T.uncons m of
      Just (c, cs) -> isUpper c && T.all nameChar cs
      Nothing -> False
    variable v = case T.uncons v of
      Just (c, cs) -> (isLower c || c == '_') && T.all nameChar cs && v `notElem` keywords
      Nothing -> False
    nameChar c = isAlphaNum c || c == '_' || c == '\''
    keywords = ["case", "class", "data", "default", "deriving", "do", "else", "foreign", "if", "import", "in", "infix", "infixl", "infixr", "instance", "let", "module", "newtype", "of", "then", "type", "where", "_"]

-- | The text of the double-quoted strings in an expression, as the offsets
-- where each starts and ends.
doubleQuoted :: Ps.Expr -> [(Int, Int)]
doubleQuoted = go
  where
    go :: (Data d) => d -> [(Int, Int)]
    go x = here x <> concat (gmapQ go x)
    here :: (Data d) => d -> [(Int, Int)]
    here x
      | Just (NixString a NixDoubleQuoted _ :: Ps.Expr) <- cast x = inside a
      | Just (NixDynamicStringAttrKey a _ :: Ps.AttrKey) <- cast x = inside a
      | otherwise = []
    inside (AnnString o c) = case (tokSpan o, tokSpan c) of
      (Just open, Just close) -> [(locOffset (spanEnd open), locOffset (spanStart close))]
      _ -> []

-- | Remove blank lines at the start and the end, and the indentation that all
-- other lines share. Lines that start inside one of the given parts of the
-- input are left as they are.
unindent :: [(Int, Int)] -> String -> String
unindent strings input = intercalate "\n" [if kept then l else drop indent l | (kept, l) <- ls]
  where
    blank = all isSpace
    starts = scanl (\o l -> o + length l + 1) 0 (lines input)
    -- Whether the line break before a line is in one of the parts.
    inPart start = or [a <= start - 1 && start - 1 < b | (a, b) <- strings]
    ls = reverse . dropWhile (blank . snd) . reverse . dropWhile (blank . snd) $ zip (inPart <$> starts) (lines input)
    indent = minimum (maxBound : [length (takeWhile (== ' ') l) | (False, l) <- ls, not (blank l)])
