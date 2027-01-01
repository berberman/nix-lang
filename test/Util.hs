module Util
  ( src,
    parsed,
    parsedFile,
    sameCode,
    nixpkgsTest,
    everyTwentieth,
  )
where

import Control.Exception (evaluate)
import Control.Monad (filterM, forM, unless)
import Data.Data (Data, cast, gmapT)
import Data.List (sort)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import GHC.Stack (HasCallStack)
import Lens.Micro (transformOf)
import Nix.Lang.Parser
import Nix.Lang.Types
import Nix.Lang.Types.Ps
import qualified Nix.Lang.Types.Syn as Syn
import System.Directory (doesDirectoryExist, doesFileExist, findExecutable, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeExtension, (</>))
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestName, TestTree)
import Test.Tasty.HUnit (assertFailure, testCaseInfo)

-- | Source code given line by line.
src :: [Text] -> Text
src = T.intercalate "\n"

-- | Parse an expression, failing the test if it does not parse.
parsed :: (HasCallStack) => Text -> Expr
parsed = either (error . parseErrorMessage) id . parseExpr

-- | Parse a file, failing the test if it does not parse.
parsedFile :: (HasCallStack) => Text -> File
parsedFile = either (error . parseErrorMessage) id . parseFile "<test>"

-- | Whether two trees are the same code: equal but for parentheses, literal
-- text split into parts, and the indentation that the lines of an indented
-- string share, which Nix removes.
sameCode :: Syn.Expr -> Syn.Expr -> Bool
sameCode x y = normalize x == normalize y
  where
    normalize = everywhere plainKey . transformOf children (\case
      NixPar _ e -> e
      NixString a NixIndented parts -> NixString a NixIndented (unindent (coalesce parts))
      NixString a k parts -> NixString a k (coalesce parts)
      NixPath a parts -> NixPath a (coalesce parts)
      e -> e)
    -- An interpolation counts as text on its line.
    unindent parts = coalesce (interleave (T.splitOn "\0" (stripIndentation template)) [i | NixStringInterpol () i <- parts])
      where
        template = T.concat [case p of NixStringLiteral () t -> t; NixStringInterpol {} -> "\0" | p <- parts]
    interleave (t : ts) (i : is) = NixStringLiteral () t : NixStringInterpol () i : interleave ts is
    interleave ts [] = NixStringLiteral () <$> ts
    interleave [] _ = []
    coalesce = \case
      NixStringLiteral () a : NixStringLiteral () b : rest -> coalesce (NixStringLiteral () (a <> b) : rest)
      NixStringLiteral () "" : rest -> coalesce rest
      p : rest -> p : coalesce rest
      [] -> []
    -- A quoted name without interpolations, such as @"2.0"@, is the name.
    plainKey :: forall a. (Data a) => a -> a
    plainKey k = case cast k of
      Just (NixDynamicStringAttrKey () parts :: Syn.AttrKey)
        | Just t <- literal parts -> fromMaybe k (cast (NixStaticAttrKey () t :: Syn.AttrKey))
      _ -> k
    literal = \case
      [] -> Just ""
      [NixStringLiteral () t] -> Just t
      _ -> Nothing
    everywhere :: (forall a. (Data a) => a -> a) -> (forall a. (Data a) => a -> a)
    everywhere f = f . gmapT (everywhere f)

-- | The text of an indented string as Nix reads it.
stripIndentation :: Text -> Text
stripIndentation t = T.intercalate "\n" (dropLastBlank (T.drop shared <$> body))
  where
    ls = T.splitOn "\n" t
    blank = T.all (== ' ')
    body = case ls of
      l : rest | blank l, not (null rest) -> rest
      _ -> ls
    shared = minimum (maxBound : [T.length (T.takeWhile (== ' ') l) | l <- body, not (blank l)])
    dropLastBlank xs = case reverse xs of
      l : rest | T.all (== ' ') l, not (null rest) -> reverse ("" : rest)
      _ -> xs

-- | All @.nix@ files in a directory tree, sorted.
nixFilesUnder :: FilePath -> IO [FilePath]
nixFilesUnder dir = do
  paths <- fmap (dir </>) <$> listDirectory dir
  files <- filterM doesFileExist paths
  dirs <- filterM doesDirectoryExist paths
  nested <- concat <$> traverse nixFilesUnder dirs
  pure (sort ([f | f <- files, takeExtension f == ".nix"] <> nested))

-- | A check of the @.nix@ files of nixpkgs, or of some of them, which gives
-- the reason a file fails, if it does. The test is skipped if there is no
-- nixpkgs.
nixpkgsTest :: TestName -> ([FilePath] -> [FilePath]) -> (FilePath -> Text -> Maybe String) -> TestTree
nixpkgsTest name select check = testCaseInfo name $
  findNixpkgs >>= \case
    Nothing -> pure "skipped: nixpkgs not found"
    Just nixpkgs -> do
      files <- select <$> nixFilesUnder nixpkgs
      failures <- fmap catMaybes . forM files $ \f -> do
        source <- T.readFile f
        fmap ((f <> ": ") <>) <$> evaluate (check f source)
      unless (null failures) . assertFailure . unlines $
        (show (length failures) <> " of " <> show (length files) <> " files failed") : take 10 failures
      pure (show (length files) <> " files")

-- | Every twentieth element, for checks that would take too long on all of
-- nixpkgs.
everyTwentieth :: [a] -> [a]
everyTwentieth xs = [x | (i, x) <- zip [0 :: Int ..] xs, i `mod` 20 == 0]

-- | The nixpkgs source tree on the @NIX_PATH@, if Nix is installed and
-- there is one.
findNixpkgs :: IO (Maybe FilePath)
findNixpkgs =
  findExecutable "nix-instantiate" >>= \case
    Nothing -> pure Nothing
    Just nixInstantiate ->
      readProcessWithExitCode nixInstantiate ["--find-file", "nixpkgs"] "" >>= \case
        (ExitSuccess, out, _) | path : _ <- lines out -> do
          exists <- doesDirectoryExist path
          pure (if exists then Just path else Nothing)
        _ -> pure Nothing
