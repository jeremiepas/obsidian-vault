module Obsidian.MarkdownSpec (spec) where

import Data.Either (isLeft)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Obsidian.Markdown
import Test.Hspec
import Test.QuickCheck

-- | Lines that make markdown awkward: headings, fences of both kinds, near-headings, blanks.
bodyLines :: Gen [Text]
bodyLines = listOf (elements pool)
  where
    pool =
      [ "# One"
      , "## Two"
      , "## Two"
      , "### Three ###"
      , "#"
      , "###### Six"
      , "####### seven"
      , "#hashtag"
      , "    # indented"
      , "   ## three spaces"
      , "```"
      , "```sh"
      , "~~~"
      , "~~~~"
      , "text"
      , "more text"
      , ""
      , "  "
      , "---"
      , "\\# escaped"
      ]

expectRight :: Either Text a -> IO a
expectRight = either (\problem -> expectationFailure (T.unpack problem) >> error "unreachable") pure

spec :: Spec
spec = do
  describe "front-matter" $ do
    it "reads name and description and leaves the body after the block" $ do
      doc <- expectRight (parseDocument "---\nname: x\ndescription: why\nmodel: haiku\n---\n\nbody\n# H\n")
      fmName (docFrontMatter doc) `shouldBe` Just "x"
      fmDescription (docFrontMatter doc) `shouldBe` Just "why"
      docBody doc `shouldBe` ["body", "# H"]

    it "reads a description with a colon when it is quoted" $ do
      doc <- expectRight (parseDocument "---\nname: x\ndescription: \"a: b\"\n---\nbody")
      fmDescription (docFrontMatter doc) `shouldBe` Just "a: b"

    it "ignores blank fields" $
      fmap docFrontMatter (parseDocument "---\nname: \"  \"\n---\nbody")
        `shouldBe` Right (FrontMatter Nothing Nothing)

    it "is absent when the file does not start with ---" $
      fmap docFrontMatter (parseDocument "# Title\ntext\n---\nname: x\n---\n")
        `shouldBe` Right (FrontMatter Nothing Nothing)

    it "is absent when the opening --- is never closed" $
      fmap docBody (parseDocument "---\nname: x\nbody\n")
        `shouldBe` Right ["---", "name: x", "body"]

    it "is refused when it is not YAML, or not a mapping" $ do
      parseDocument "---\nname: [unclosed\n---\nbody" `shouldSatisfy` isLeft
      parseDocument "---\n- a\n- b\n---\nbody" `shouldSatisfy` isLeft

    it "an empty block gives no fields" $
      fmap docFrontMatter (parseDocument "---\n---\nbody")
        `shouldBe` Right (FrontMatter Nothing Nothing)

    it "normalises CRLF line endings" $
      fmap docBody (parseDocument "a\r\n# H\r\n") `shouldBe` Right ["a", "# H"]

  describe "headings" $ do
    it "reads ATX headings of level 1 to 6 and drops the closing marks" $ do
      headingOf "# A" `shouldBe` Just (1, "A")
      headingOf "###### F" `shouldBe` Just (6, "F")
      headingOf "## B ##" `shouldBe` Just (2, "B")
      headingOf "## C#" `shouldBe` Just (2, "C#")
      headingOf "   ### D" `shouldBe` Just (3, "D")
      headingOf "#" `shouldBe` Just (1, "")
      headingOf "##   spaced    out  " `shouldBe` Just (2, "spaced out")

    it "is not a heading without a blank after the marks, past six marks, or indented four spaces" $ do
      headingOf "#hashtag" `shouldBe` Nothing
      headingOf "####### seven" `shouldBe` Nothing
      headingOf "    # code" `shouldBe` Nothing
      headingOf "text # not" `shouldBe` Nothing

  describe "sections" $ do
    it "puts the text before the first heading in a section of its own" $ do
      let sections = splitSections ["intro", "", "# A", "a", "## B", "b"]
      map rsHeading sections `shouldBe` [Nothing, Just (1, "A"), Just (2, "B")]
      map rsLines sections `shouldBe` [["intro", ""], ["# A", "a"], ["## B", "b"]]

    it "has no preamble section when the body starts with a heading, and none for an empty body" $ do
      map rsHeading (splitSections ["# A", "a"]) `shouldBe` [Just (1, "A")]
      splitSections [] `shouldBe` []

    it "does not read a heading inside a fenced code block" $ do
      let sections =
            splitSections
              ["# A", "```", "# not", "```", "~~~~", "## nor", "~~~", "still code", "~~~~", "## B"]
      map rsHeading sections `shouldBe` [Just (1, "A"), Just (2, "B")]

    it "keeps a fence open to the end of the file when it is never closed" $
      map rsHeading (splitSections ["# A", "```", "# not a heading"]) `shouldBe` [Just (1, "A")]

    it "does not close a fence with the other kind of fence, or a shorter one" $
      map rsHeading (splitSections ["```", "~~~", "``", "# x", "```", "# y"])
        `shouldBe` [Nothing, Just (1, "y")]

    it "covers every line exactly once, in order, for any body" $
      forAll bodyLines $ \lines' -> concatMap rsLines (splitSections lines') === lines'

    it "is stable: splitting what was split gives the same sections" $
      forAll bodyLines $ \lines' ->
        let sections = splitSections lines'
         in splitSections (concatMap rsLines sections) === sections

    it "gives a heading to every section but, perhaps, the first" $
      forAll bodyLines $ \lines' -> all ((/= Nothing) . rsHeading) (drop 1 (splitSections lines'))

  describe "repeated headings" $ do
    it "numbers the later ones" $
      uniqueHeadings ["A", "B", "A", "A", "B"] `shouldBe` ["A", "B", "A (2)", "A (3)", "B (2)"]

    it "renames a later heading that already reads like a number" $
      uniqueHeadings ["A", "A", "A (2)"] `shouldBe` ["A", "A (2)", "A (2) (2)"]

    it "gives unique headings, as many as it was given" $
      property $ \(headings :: [String]) ->
        let out = uniqueHeadings (map T.pack headings)
         in length out === length headings .&&. nub out === out

    it "leaves unique headings alone" $
      property $ \(headings :: [Int]) ->
        let unique = map (T.pack . show) (nub headings)
         in uniqueHeadings unique === unique

    it "has a name for an empty heading" $ untitled `shouldBe` "(untitled)"

  describe "the text of a note" $ do
    it "puts a line break after every line of the body" $
      fmap documentText (parseDocument "---\nname: x\n---\n# H\ntext")
        `shouldBe` Right "# H\ntext\n"

  describe "wikilinks" $ do
    it "reads a target, an alias, a heading and a block reference" $ do
      wikiLinks "See [[A]], [[B|alias]], [[C#Heading]] and [[D^block]]."
        `shouldBe` ["A", "B", "C", "D"]

    it "keeps one entry per occurrence, in order" $
      wikiLinks "[[A]] then [[B]] then [[A]]" `shouldBe` ["A", "B", "A"]

    it "ignores an empty target and an unclosed link" $ do
      wikiLinks "[[]] [[|alias]] [[#Heading]]" `shouldBe` []
      wikiLinks "an [[unclosed link" `shouldBe` []

    it "does not read a link inside a fenced code block" $
      wikiLinks "```\n[[code]]\n```\n[[prose]]" `shouldBe` ["prose"]

  describe "tags" $ do
    it "reads tags after a blank, including nested ones" $
      tags "one #two three #four/five" `shouldBe` ["two", "four/five"]

    it "keeps one entry per occurrence, in order" $
      tags "#todo then #done then #todo" `shouldBe` ["todo", "done", "todo"]

    it "does not read the marks of an ATX heading as a tag, but reads the rest of the line" $
      tags "## Heading #tag" `shouldBe` ["tag"]

    it "does not read a tag without a word boundary, or one made only of digits" $ do
      tags "text#notatag #yes" `shouldBe` ["yes"]
      tags "#1984 #123abc" `shouldBe` ["123abc"]

    it "does not read a tag inside a code block or an indented block" $ do
      tags "```\n#code\n```\n#prose" `shouldBe` ["prose"]
      tags "    #indented\n#prose" `shouldBe` ["prose"]

    it "does not read an empty tag" $ tags "# #!" `shouldBe` []
