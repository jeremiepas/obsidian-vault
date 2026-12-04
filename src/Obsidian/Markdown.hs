-- | The markdown of an Obsidian note, read line by line, all pure: the YAML front-matter, the split
-- of the body into sections at ATX headings, and the wikilinks and tags written in the text.
--
-- A note is read with 'parseDocument': its front-matter is the block between a first line @---@ and
-- the next line @---@ (or @...@), read as YAML with the @name@ and @description@ fields taken, and its
-- body is what follows. The body is cut into sections at ATX headings with 'splitSections', where a
-- line inside a fenced code block (@\`\`\`@ or @~~~@) is never a heading, and 'wikiLinks' and 'tags'
-- read the links and the tags of the prose in the same way.
--
-- >>> fmap (wikiLinks . documentText) (parseDocument "See [[Other]] and #todo.")
-- Right ["Other"]
module Obsidian.Markdown
  ( -- * A note
    FrontMatter (..)
  , Document (..)
  , parseDocument
  , documentText
    -- * Sections
  , RawSection (..)
  , splitSections
  , headingOf
  , uniqueHeadings
  , untitled
    -- * Links and tags
  , proseLines
  , wikiLinks
  , tags
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KM
import Data.Char (isAlphaNum, isControl, isDigit, isSpace)
import Data.List qualified as List
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Yaml qualified as Yaml

-- | The fields the library reads from the YAML front-matter of a note. Every other field is ignored.
data FrontMatter = FrontMatter
  { fmName :: Maybe Text
  -- ^ The @name@ field, trimmed, when it is a non-blank string.
  , fmDescription :: Maybe Text
  -- ^ The @description@ field, trimmed, when it is a non-blank string.
  }
  deriving stock (Eq, Show)

-- | A note: what its front-matter says, and the lines of its body.
data Document = Document
  { docFrontMatter :: FrontMatter
  , docBody :: [Text]
  -- ^ The lines of the body, with the line endings normalised to @\\n@ and the blank lines that
  -- separated them from the front-matter dropped.
  }
  deriving stock (Eq, Show)

-- | The front-matter and the body of a note. Left when the front-matter is there but cannot be read.
--
-- The front-matter is a block between a first line @---@ and the next line @---@ (or @...@); a first
-- @---@ with no closing line is not front-matter, and a note need not start with one.
parseDocument :: Text -> Either Text Document
parseDocument text = case allLines of
  (first : rest)
    | isDelimiter first
    , (block, _ : after) <- break isClosing rest -> do
        front <- readFrontMatter (T.unlines block)
        pure (Document front (dropWhile blank after))
  _ -> pure (Document (FrontMatter Nothing Nothing) (dropWhile blank allLines))
  where
    allLines = map (T.dropWhileEnd (== '\r')) (T.lines text)
    isDelimiter l = T.stripEnd l == "---"
    isClosing l = isDelimiter l || T.stripEnd l == "..."
    blank = T.all isSpace

-- | The body of a document as text, with a line break after every line.
documentText :: Document -> Text
documentText = T.unlines . docBody

readFrontMatter :: Text -> Either Text FrontMatter
readFrontMatter block = case Yaml.decodeEither' (encodeUtf8 block) of
  Left err -> Left ("the front-matter is not valid YAML: " <> T.pack (Yaml.prettyPrintParseException err))
  Right Null -> Right (FrontMatter Nothing Nothing)
  Right (Object o) -> Right (FrontMatter (field "name" o) (field "description" o))
  Right _ -> Left "the front-matter is not a mapping"
  where
    field key o = case KM.lookup key o of
      Just (String s) | not (T.null (T.strip s)) -> Just (T.strip s)
      _ -> Nothing

-- | A run of lines: the heading that opens it (level and text), if any, and all its lines, heading
-- line included.
data RawSection = RawSection
  { rsHeading :: Maybe (Int, Text)
  -- ^ The level and the text of the heading that opens the section, or 'Nothing' for the preamble.
  , rsLines :: [Text]
  -- ^ Every line of the section, in file order, the line of the heading included.
  }
  deriving stock (Eq, Show)

-- | Split the lines of a body at their ATX headings: one to six @#@ after at most three spaces, then
-- a blank or the end of the line. The lines of the sections, put end to end, are the lines given.
-- Every line belongs to exactly one section, in file order: the line of a heading opens its section,
-- and the lines before the first heading form a section of their own, with no heading. A line inside
-- a fenced code block (@\`\`\`@ or @~~~@) is never a heading, and a fence that is never closed stays
-- open to the end of the lines.
splitSections :: [Text] -> [RawSection]
splitSections = finish . List.foldl' step (Nothing, [])
  where
    -- State: the open fence, and the sections so far, the current one first with its lines reversed.
    step :: (Maybe Fence, [RawSection]) -> Text -> (Maybe Fence, [RawSection])
    step (fence, sections) line =
      let fence' = fenceAfter fence line
          heading
            | isJust fence || isJust fence' = Nothing
            | otherwise = headingOf line
       in case (heading, sections) of
            (Just h, _) -> (fence', RawSection (Just h) [line] : sections)
            (Nothing, current : earlier) -> (fence', current {rsLines = line : rsLines current} : earlier)
            (Nothing, []) -> (fence', [RawSection Nothing [line]])
    finish (_, sections) = reverse [s {rsLines = reverse (rsLines s)} | s <- sections]

-- | The level and the text of an ATX heading line. The closing @#@ run of the heading is dropped,
-- blanks are collapsed to one space and control characters are removed, so that the text can be part
-- of a key.
headingOf :: Text -> Maybe (Int, Text)
headingOf line
  | not (indentOk line) = Nothing
  | level < 1 || level > 6 = Nothing
  | not (T.null rest) && not (isSpace (T.head rest)) = Nothing
  | otherwise = Just (level, clean (dropClosing (T.strip rest)))
  where
    (hashes, rest) = T.span (== '#') (indented line)
    level = T.length hashes
    dropClosing t =
      let stripped = T.dropWhileEnd (== '#') t
       in if T.null stripped || isSpace (T.last stripped) then T.stripEnd stripped else t
    clean = T.unwords . T.words . T.filter (not . isControl)

-- | The heading given to an empty heading (@#@ alone), so that its section can still be named.
untitled :: Text
untitled = "(untitled)"

-- | Make headings unique, in order, so that a heading names one section of a note. Input and output
-- have the same length. The first use of a heading keeps its text; the next ones of the same text
-- become @heading (2)@, @heading (3)@, ... A later heading that really reads @heading (2)@ is then
-- renamed in turn, so that the result has no duplicate.
uniqueHeadings :: [Text] -> [Text]
uniqueHeadings = go Set.empty
  where
    go :: Set Text -> [Text] -> [Text]
    go _ [] = []
    go used (h : hs) =
      let chosen = firstJust [c | c <- h : [h <> " (" <> T.pack (show n) <> ")" | n <- [2 :: Int ..]], c `Set.notMember` used]
       in chosen : go (Set.insert chosen used) hs
    firstJust = \case
      (x : _) -> x
      [] -> ""

-- | The lines that are written as ordinary markdown, so that the links and the tags of the note are
-- read where a reader sees them: the lines of a fenced code block contribute nothing, marks included,
-- and a line indented by four spaces or more (an indented block) is left out. The marks of an ATX
-- heading are still there; 'tags' drops them.
proseLines :: [Text] -> [Text]
proseLines = go Nothing
  where
    go :: Maybe Fence -> [Text] -> [Text]
    go _ [] = []
    go fence (line : rest)
      | isNothing fence' && isNothing fence, not (indentedCode line) = line : go fence' rest
      | otherwise = go fence' rest
      where
        fence' = fenceAfter fence line

-- | The targets of the wikilinks of the text, in order, one entry per occurrence: @[[Note]]@,
-- @[[Note|alias]]@, @[[Note#Heading]]@ and @[[Note^block]]@ give @Note@, with blanks stripped from
-- both its ends. A wikilink whose target is empty does not count, and neither does an unclosed
-- @[[@. What a code block holds is not read; inside a line, code spans are not told apart from the
-- text.
wikiLinks :: Text -> [Text]
wikiLinks = concatMap wikiLinksLine . proseLines . T.lines

-- | The wikilinks of one line: the text between a @\[\[@ and the next @\]\]@, up to the @|@ that
-- separates an alias and the @#@ or @^@ that starts a heading or a block reference.
wikiLinksLine :: Text -> [Text]
wikiLinksLine line = case T.breakOn "[[" line of
  (_, found)
    | not (T.isPrefixOf "[[" found) -> []
    | otherwise -> case T.breakOn "]]" (T.drop 2 found) of
        (body, more)
          | T.null more -> [] -- an unclosed [[ is not a link
          | T.null target -> again
          | otherwise -> target : again
          where
            target = T.strip (T.takeWhile (`notElem` ['|', '#', '^']) body)
            again = wikiLinksLine (T.drop 2 more)

-- | The tags of the text, in order, one entry per occurrence. A tag is a @#@ preceded by the start of
-- the line or a blank, followed by its name: letters or digits, with @_@, @-@ and @/@ for nested tags.
-- A name with no character but digits is not a tag (so that @#1984@ is not), and neither is a @#@
-- without one. The run of @#@ that opens an ATX heading is not a tag, but the rest of its line is
-- still read, so that @## Note #todo@ holds @todo@. What a code block holds is not read.
tags :: Text -> [Text]
tags = concatMap tagsLine . proseLines . T.lines

-- | The tags of one line, after the marks of its heading, if it is one, are dropped.
tagsLine :: Text -> [Text]
tagsLine line = afterBlank withoutMarks
  where
    -- The marks of an ATX heading are not tags: drop them and read the rest of the line.
    marks = T.length (T.takeWhile (== '#') line)
    withoutMarks
      | 1 <= marks && marks <= 6
      , Just after <- T.stripPrefix (T.replicate marks "#") line
      , T.null after || isSpace (T.head after) = after
      | otherwise = line

-- | The tag characters that follow a @#@: letters, digits, @_@, @-@ and @/@.
isTagCharacter :: Char -> Bool
isTagCharacter c = isAlphaNum c || c == '_' || c == '-' || c == '/'

-- | A tag name has a character, and one that is not a digit.
isTag :: Text -> Bool
isTag name = not (T.null name) && T.any (not . isDigit) name

-- | Read a line from a position whose previous character is the start of the line or a blank.
afterBlank :: Text -> [Text]
afterBlank text = case T.uncons text of
  Nothing -> []
  Just ('#', after) -> case T.span isTagCharacter after of
    (name, more)
      | isTag name -> name : afterWord more
    _ -> afterWord after
  Just (c, after)
    | isSpace c -> afterBlank after
    | otherwise -> afterWord after

-- | Read from a position whose previous character is not a blank: a tag here would have no word
-- boundary, so the scan resumes after the next blank.
afterWord :: Text -> [Text]
afterWord text = case T.uncons text of
  Nothing -> []
  Just (c, after)
    | isSpace c -> afterBlank after
    | otherwise -> afterWord after

-- | The state of a fenced code block after one more line: the fence still open, a new fence, or
-- nothing. A fence opens with a run of @\`\`\`@ or @~~~@ of three or more, after no more than three
-- spaces; a @\`\`\`@ fence never holds another @\`@ in its marks; a fence closes with a run of the
-- same character of at least its length, with nothing else on the line.
fenceAfter :: Maybe Fence -> Text -> Maybe Fence
fenceAfter (Just open@(Fence c n)) line
  | closes = Nothing
  | otherwise = Just open
  where
    (run, rest) = T.span (== c) (indented line)
    closes = indentOk line && T.length run >= n && T.all isSpace rest
fenceAfter Nothing line
  | not (indentOk line) = Nothing
  | (c == '`' || c == '~') && T.length run >= 3 && not (c == '`' && T.any (== '`') rest) =
      Just (Fence c (T.length run))
  | otherwise = Nothing
  where
    body = indented line
    c = if T.null body then ' ' else T.head body
    (run, rest) = T.span (== c) body

-- | An open fence: its character and the length of the run that opened it.
data Fence = Fence Char Int

-- | At most three spaces of indentation.
indentOk :: Text -> Bool
indentOk line = T.length (T.takeWhile (== ' ') line) <= 3

-- | The line without the spaces of its indentation.
indented :: Text -> Text
indented = T.dropWhile (== ' ')

-- | An indented block: four spaces or more, which markdown reads as code.
indentedCode :: Text -> Bool
indentedCode line = T.length (T.takeWhile (== ' ') line) >= 4
