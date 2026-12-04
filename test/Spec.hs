module Main (main) where

import Obsidian.CanvasSpec qualified
import Obsidian.MarkdownSpec qualified
import Test.Hspec (describe, hspec)

main :: IO ()
main = hspec $ do
  describe "Obsidian.Markdown" Obsidian.MarkdownSpec.spec
  describe "Obsidian.Canvas" Obsidian.CanvasSpec.spec
