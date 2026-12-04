module Obsidian.CanvasSpec (spec) where

import Data.Either (isLeft)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Obsidian.Canvas
import Test.Hspec

fixture :: FilePath -> FilePath
fixture name = "test/fixtures/canvas/" <> name

readFixture :: FilePath -> IO T.Text
readFixture = TIO.readFile . fixture

expectRight :: Either T.Text a -> IO a
expectRight = either (\problem -> expectationFailure (T.unpack problem) >> error "unreachable") pure

parseFixture :: FilePath -> IO Canvas
parseFixture name = readFixture name >>= expectRight . parseCanvas

expectFirst :: [a] -> IO a
expectFirst [] = expectationFailure "expected a first element" >> error "unreachable"
expectFirst (value : _) = pure value

expectNth :: Int -> [a] -> IO a
expectNth index values = case drop index values of
  value : _ -> pure value
  [] -> expectationFailure "expected an element" >> error "unreachable"

refused :: T.Text -> Expectation
refused text = parseCanvas text `shouldSatisfy` isLeft

spec :: Spec
spec = do
  describe "the canvas codec" $ do
    it "reads the nodes and the edges of a recorded canvas, in file order" $ do
      canvas <- parseFixture "workflow.canvas"
      map canvasNodeId (canvasNodes canvas)
        `shouldBe` ["title", "s0", "g_route", "s1", "g_review", "s2"]
      map canvasNodeType (canvasNodes canvas)
        `shouldBe` replicate 6 "text"
      map canvasEdgeId (canvasEdges canvas)
        `shouldBe` ["e0-1", "e1-2", "e2-0", "e-s0-route", "e-s1-review"]
      map canvasEdgeFrom (canvasEdges canvas)
        `shouldBe` ["s0", "s1", "s2", "s0", "s1"]
      map canvasEdgeTo (canvasEdges canvas)
        `shouldBe` ["s1", "s2", "s0", "g_route", "g_review"]

    it "keeps the layout, the colour and the optional edge fields" $ do
      canvas <- parseFixture "workflow.canvas"
      firstNode <- expectFirst (canvasNodes canvas)
      canvasNodeX firstNode `shouldBe` 0
      canvasNodeY firstNode `shouldBe` 0
      canvasNodeWidth firstNode `shouldBe` 400
      canvasNodeHeight firstNode `shouldBe` 120
      canvasNodeText firstNode `shouldBe` Just "Example canvas"
      loop <- expectNth 2 (canvasEdges canvas)
      canvasEdgeFromSide loop `shouldBe` Just "left"
      canvasEdgeToSide loop `shouldBe` Just "left"
      canvasEdgeLabel loop `shouldBe` Just "loop"

    it "writes a canvas back to the same document" $ do
      canvas <- parseFixture "workflow.canvas"
      parseCanvas (encodeCanvas canvas) `shouldBe` Right canvas

    it "writes no null fields" $ do
      canvas <- parseFixture "workflow.canvas"
      encodeCanvas canvas `shouldNotSatisfy` T.isInfixOf "null"

    it "reads an empty canvas and writes it back" $ do
      canvas <- expectRight (parseCanvas "{\"nodes\": [], \"edges\": []}")
      canvas `shouldBe` Canvas [] []
      parseCanvas (encodeCanvas canvas) `shouldBe` Right canvas

    it "accepts a canvas without an edges array" $
      parseCanvas "{\"nodes\": []}" `shouldBe` Right (Canvas [] [])

    it "keeps the fields of a file node and of a full edge" $ do
      let text =
            "{\"nodes\":[{\"id\":\"n\",\"type\":\"file\",\"x\":0,\"y\":1,\"width\":2,\"height\":3,\"color\":\"4\",\"file\":\"a.md\",\"subpath\":\"#H\"}],"
              <> "\"edges\":[{\"id\":\"e\",\"fromNode\":\"n\",\"toNode\":\"n\",\"fromSide\":\"top\",\"toSide\":\"bottom\",\"fromEnd\":\"none\",\"toEnd\":\"arrow\",\"color\":\"1\",\"label\":\"loop\"}]}"
      canvas <- expectRight (parseCanvas text)
      node <- expectFirst (canvasNodes canvas)
      canvasNodeFile node `shouldBe` Just "a.md"
      canvasNodeSubpath node `shouldBe` Just "#H"
      edge <- expectFirst (canvasEdges canvas)
      canvasEdgeFromEnd edge `shouldBe` Just "none"
      canvasEdgeToEnd edge `shouldBe` Just "arrow"
      parseCanvas (encodeCanvas canvas) `shouldBe` Right canvas

    it "refuses a canvas that is not JSON" $ do
      text <- readFixture "not-json.canvas"
      case parseCanvas text of
        Left problem -> problem `shouldSatisfy` T.isInfixOf "not JSON"
        Right _ -> expectationFailure "a malformed canvas must be refused"

    it "refuses an edge to a node the canvas does not hold" $ do
      text <- readFixture "missing-node.canvas"
      case parseCanvas text of
        Left problem -> do
          problem `shouldSatisfy` T.isInfixOf "s9"
          problem `shouldSatisfy` T.isInfixOf "does not hold"
        Right _ -> expectationFailure "an edge to a missing node must be refused"

  describe "the strict decoder" $ do
    it "refuses an unknown top-level field" $
      refused "{\"nodes\": [], \"edges\": [], \"routing\": {}}"

    it "refuses an unknown node field" $
      refused "{\"nodes\": [{\"id\": \"a\", \"type\": \"text\", \"x\": 0, \"y\": 0, \"width\": 1, \"height\": 1, \"role\": \"title\"}], \"edges\": []}"

    it "refuses an unknown edge field" $
      refused "{\"nodes\": [], \"edges\": [{\"id\": \"e\", \"fromNode\": \"a\", \"toNode\": \"a\", \"weight\": 2}]}"

    it "refuses an unknown node type" $
      refused "{\"nodes\": [{\"id\": \"a\", \"type\": \"widget\", \"x\": 0, \"y\": 0, \"width\": 1, \"height\": 1}], \"edges\": []}"

    it "refuses an unknown side or end" $ do
      refused "{\"nodes\": [], \"edges\": [{\"id\": \"e\", \"fromNode\": \"a\", \"toNode\": \"a\", \"fromSide\": \"middle\"}]}"
      refused "{\"nodes\": [], \"edges\": [{\"id\": \"e\", \"fromNode\": \"a\", \"toNode\": \"a\", \"toEnd\": \"triangle\"}]}"

    it "refuses a missing required field" $ do
      refused "{\"nodes\": [{\"id\": \"a\", \"type\": \"text\", \"x\": 0, \"y\": 0, \"width\": 1}], \"edges\": []}"
      refused "{\"nodes\": [{\"id\": \"a\", \"type\": \"text\", \"x\": 0, \"y\": 0, \"width\": 1, \"height\": 1}], \"edges\": [{\"id\": \"e\", \"fromNode\": \"a\"}]}"

    it "refuses a field of the wrong type" $ do
      refused "{\"nodes\": [{\"id\": \"a\", \"type\": \"text\", \"x\": \"left\", \"y\": 0, \"width\": 1, \"height\": 1}], \"edges\": []}"
      refused "{\"nodes\": [{\"id\": \"a\", \"type\": \"text\", \"x\": 0, \"y\": 0, \"width\": 1, \"height\": 1, \"text\": 3}], \"edges\": []}"

    it "refuses a document that is not an object, or whose arrays are not arrays" $ do
      refused "[]"
      refused "{\"nodes\": {}}"
      refused "{\"nodes\": [], \"edges\": {}}"

    it "refuses a node or an edge that is not an object" $ do
      refused "{\"nodes\": [1], \"edges\": []}"
      refused "{\"nodes\": [], \"edges\": [1]}"

    it "refuses a repeated node or edge identifier" $ do
      refused "{\"nodes\": [{\"id\": \"a\", \"type\": \"text\", \"x\": 0, \"y\": 0, \"width\": 1, \"height\": 1}, {\"id\": \"a\", \"type\": \"text\", \"x\": 0, \"y\": 0, \"width\": 1, \"height\": 1}], \"edges\": []}"
      refused "{\"nodes\": [], \"edges\": [{\"id\": \"e\", \"fromNode\": \"a\", \"toNode\": \"a\"}, {\"id\": \"e\", \"fromNode\": \"a\", \"toNode\": \"a\"}]}"

    it "refuses a canvas with no nodes array" $
      refused "{\"edges\": []}"
