-- | The changes made by an edit, as replacements of parts of the source.
--
-- Editors and language servers apply changes as text edits rather than as a
-- new file: a small edit keeps the cursor, the selection and the undo
-- history of the rest of the file. 'textEdits' compares a parsed file with an
-- edited version of it and gives replacements that turn the source into the
-- 'Nix.Lang.ExactPrint.exactPrint' of the edited file, touching only what
-- changed. Code that was moved is replaced, not moved.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- >
-- > import Lens.Micro (over)
-- > import Nix.Lang.Edit
-- > import Nix.Lang.TextEdit
-- > import Nix.Lang.Types.Ps (File)
-- >
-- > -- Given "{ a = 1; b = 2; }", this gives a single edit, replacing the 2
-- > -- with 3.
-- > bump :: File -> [TextEdit]
-- > bump file = textEdits file (over (root . attr ["b"] . int) (+ 1) file)
--
-- Positions here count characters (Unicode code points), as t'SrcLoc' does.
-- The Language Server Protocol counts UTF-16 code units by default: convert
-- with 'fromUtf16Position' and 'toUtf16Position'.
module Nix.Lang.TextEdit
  ( TextEdit (..),
    textEdits,
    applyTextEdits,

    -- * Positions in UTF-16
    fromUtf16Position,
    toUtf16Position,
  )
where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Nix.Lang.Annotation (SrcLoc (..), SrcSpan (..), advanceLoc, startLoc)
import Nix.Lang.ExactPrint (exactPrintTokens)
import Nix.Lang.Types.Ps (File)

-- | Replace a part of the source with new text. An empty span inserts.
data TextEdit = TextEdit
  { editSpan :: !SrcSpan,
    editText :: !Text
  }
  deriving (Show, Eq)

-- | The edits that turn a parsed file into an edited version of it, in
-- source order and not overlapping. The first argument must be the file as
-- it was parsed, and the second must come from it by edits (rather than by
-- parsing something else).
--
-- A token of the edited file is kept if it was parsed from the source and
-- prints as it did there, together with the whitespace and comments in
-- front of it. Everything between kept tokens is replaced, apart from the
-- text the old and the new version have in common at either end.
textEdits :: File -> File -> [TextEdit]
textEdits old new = locate oldText (go (-1) 0 oldText [] newPieces)
  where
    (oldText, oldPieces) = pieces old
    (_, newPieces) = pieces new
    -- The old pieces by origin: their position, where they start in the old
    -- text, and their text.
    oldByOrigin =
      Map.fromList
        [ (origin, (j, start, t))
        | (j, start, (Just origin, t)) <- zip3 [0 :: Int ..] (scanl (+) 0 (T.length . snd <$> oldPieces)) oldPieces
        ]
    -- Walk the new pieces, keeping those that match an old piece later than
    -- the last one kept, and replacing the rest. The offset is where the
    -- last kept old piece ends, and the old text from there is given.
    go lastOld offset oldRest skipped = \case
      (Just origin, t) : rest
        | Just (j, start, t') <- Map.lookup origin oldByOrigin,
          j > lastOld,
          t == t' ->
            let (before, kept) = T.splitAt (start - offset) oldRest
             in replacement offset before (T.concat (reverse skipped))
                  <> go j (start + T.length t) (T.drop (T.length t) kept) [] rest
      (_, t) : rest -> go lastOld offset oldRest (t : skipped) rest
      [] -> replacement offset oldRest (T.concat (reverse skipped))
    -- Replace old text at an offset with new text, apart from what the two
    -- have in common at either end.
    replacement offset before after
      | before == after = []
      | otherwise = [(offset + prefix, offset + T.length before - suffix, T.drop prefix (T.dropEnd suffix after))]
      where
        prefix = commonLength before after
        suffix = commonLength (T.reverse (T.drop prefix before)) (T.reverse (T.drop prefix after))
    commonLength a b = maybe 0 (\(p, _, _) -> T.length p) (T.commonPrefixes a b)

-- | Where a piece of printed output comes from: a token parsed from the
-- source, or the end of the file.
data Origin = Token SrcSpan | EndOfFile
  deriving (Eq, Ord)

-- | The output of exact printing cut into pieces: one per token (the
-- whitespace and comments in front of it, and its text), and the end of the
-- file. Tokens made by edits have no origin.
pieces :: File -> (Text, [(Maybe Origin, Text)])
pieces file = (text, zip (fmap (fmap Token . fst) toks <> [Just EndOfFile]) (cut 0 text (snd <$> toks)))
  where
    (text, toks) = exactPrintTokens file
    cut at rest = \case
      [] -> [rest]
      end : ends -> let (piece, rest') = T.splitAt (end - at) rest in piece : cut end rest' ends

-- | Turn offsets in a text into locations, for edits in order.
locate :: Text -> [(Int, Int, Text)] -> [TextEdit]
locate text = go startLoc text
  where
    go _ _ [] = []
    go loc rest ((s, e, t) : edits) =
      let (beforeStart, fromStart) = T.splitAt (s - locOffset loc) rest
          start = advanceLoc loc beforeStart
          (inside, fromEnd) = T.splitAt (e - s) fromStart
          end = advanceLoc start inside
       in TextEdit (SrcSpan start end) t : go end fromEnd edits

-- | Apply edits, as given by 'textEdits', to the source they refer to.
applyTextEdits :: [TextEdit] -> Text -> Text
applyTextEdits edits src = T.concat (go 0 src edits)
  where
    go _ rest [] = [rest]
    go pos rest (TextEdit (SrcSpan s e) t : more) =
      let (kept, rest') = T.splitAt (locOffset s - pos) rest
       in kept : t : go (locOffset e) (T.drop (locOffset e - locOffset s) rest') more

-- | The offset in characters of a position given as a line (from 0) and a
-- column in UTF-16 code units (from 0), as in the Language Server Protocol.
-- Lines end at line feeds, and a column past the end of its line means the
-- end of the line, before the carriage return of a CRLF line ending.
-- 'Nothing' if there is no such line.
fromUtf16Position :: Text -> (Int, Int) -> Maybe Int
fromUtf16Position src (line, column) = case drop line (lineStarts src) of
  start : _ | line >= 0 -> Just (start + within column (T.unpack (lineText start)))
  _ -> Nothing
  where
    lineText start = let l = T.takeWhile (/= '\n') (T.drop start src) in fromMaybe l (T.stripSuffix "\r" l)
    within col (c : cs) | col > 0 = 1 + within (col - utf16Length c) cs
    within _ _ = 0

-- | A location as a line (from 0) and a column in UTF-16 code units (from
-- 0), as in the Language Server Protocol.
toUtf16Position :: Text -> SrcLoc -> (Int, Int)
toUtf16Position src loc =
  ( locLine loc - 1,
    sum (utf16Length <$> T.unpack (T.takeEnd (locColumn loc - 1) (T.take (locOffset loc) src)))
  )

lineStarts :: Text -> [Int]
lineStarts src = 0 : [i + 1 | (i, c) <- zip [0 ..] (T.unpack src), c == '\n']

utf16Length :: Char -> Int
utf16Length c = if fromEnum c >= 0x10000 then 2 else 1
