-- | The JSON Canvas document of an Obsidian vault: nodes, edges, a strict decoder and an encoder.
--
-- 'parseCanvas' reads the JSON interchange and refuses anything it does not know: an unknown
-- top-level field, node field or edge field, an unknown node type, an unknown side or end, a missing
-- required field, a repeated identifier, or an edge to a node the document does not hold. Nothing is
-- read partially. 'encodeCanvas' writes the same document back, keeping every field it holds and
-- omitting absent optional fields.
--
-- >>> fmap (map canvasNodeId . canvasNodes) (parseCanvas "{\"nodes\": [], \"edges\": []}")
-- Right []
module Obsidian.Canvas
  ( -- * The document
    Canvas (..)
  , CanvasNode (..)
  , CanvasEdge (..)
    -- * The codec
  , parseCanvas
  , encodeCanvas
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, (.=))
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as LBS
import Data.Scientific (Scientific)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Vector qualified as V

-- | A JSON Canvas document: its nodes and the edges between them.
data Canvas = Canvas
  { canvasNodes :: [CanvasNode]
  -- ^ The nodes of the document, in file order.
  , canvasEdges :: [CanvasEdge]
  -- ^ The edges of the document, in file order.
  }
  deriving stock (Eq, Show)

-- | A node of a JSON Canvas document. The fields common to every node are given; the fields of one
-- kind of node are kept as optional values and written back only when they are present.
data CanvasNode = CanvasNode
  { canvasNodeId :: Text
  -- ^ The identifier of the node, unique in the document.
  , canvasNodeType :: Text
  -- ^ Its kind: @text@, @file@, @link@ or @group@.
  , canvasNodeX :: Scientific
  -- ^ The horizontal position of its top-left corner.
  , canvasNodeY :: Scientific
  -- ^ The vertical position of its top-left corner.
  , canvasNodeWidth :: Scientific
  -- ^ Its width.
  , canvasNodeHeight :: Scientific
  -- ^ Its height.
  , canvasNodeColor :: Maybe Text
  -- ^ Its colour, a preset such as @\"1\"@ or a hexadecimal colour.
  , canvasNodeText :: Maybe Text
  -- ^ The text of a @text@ node.
  , canvasNodeFile :: Maybe Text
  -- ^ The file of a @file@ node.
  , canvasNodeSubpath :: Maybe Text
  -- ^ The heading or block of the file of a @file@ node.
  , canvasNodeUrl :: Maybe Text
  -- ^ The address of a @link@ node.
  , canvasNodeLabel :: Maybe Text
  -- ^ The label of a @group@ node.
  , canvasNodeBackground :: Maybe Text
  -- ^ The background colour of a @group@ node.
  , canvasNodeBackgroundStyle :: Maybe Text
  -- ^ How the background of a @group@ node is drawn: @cover@, @ratio@ or @repeat@.
  }
  deriving stock (Eq, Show)

-- | An edge of a JSON Canvas document, from one node to another.
data CanvasEdge = CanvasEdge
  { canvasEdgeId :: Text
  -- ^ The identifier of the edge, unique in the document.
  , canvasEdgeFrom :: Text
  -- ^ The identifier of the node the edge leaves.
  , canvasEdgeTo :: Text
  -- ^ The identifier of the node the edge reaches.
  , canvasEdgeFromSide :: Maybe Text
  -- ^ The side of the source node the edge leaves: @top@, @right@, @bottom@ or @left@.
  , canvasEdgeToSide :: Maybe Text
  -- ^ The side of the target node the edge reaches: @top@, @right@, @bottom@ or @left@.
  , canvasEdgeFromEnd :: Maybe Text
  -- ^ The end drawn at the source: @none@ or @arrow@.
  , canvasEdgeToEnd :: Maybe Text
  -- ^ The end drawn at the target: @none@ or @arrow@.
  , canvasEdgeColor :: Maybe Text
  -- ^ The colour of the edge, a preset such as @\"1\"@ or a hexadecimal colour.
  , canvasEdgeLabel :: Maybe Text
  -- ^ The label written on the edge.
  }
  deriving stock (Eq, Show)

-- | Read a JSON Canvas document. A document that is not a JSON object, that has no nodes array, or
-- that holds anything the format does not define is refused with the reason, never read partially.
parseCanvas :: Text -> Either Text Canvas
parseCanvas text = do
  value <- case eitherDecodeStrict' (encodeUtf8 text) of
    Left _ -> Left "the canvas is not JSON"
    Right decoded -> Right decoded
  objectValue <- case value of
    Object found -> Right found
    _ -> Left "the canvas is not a JSON object"
  rejectUnknown "the canvas" topLevelKeys objectValue
  nodesValue <- maybe (Left "the canvas has no nodes array") Right (lookupKey "nodes" objectValue)
  nodeValues <- asArray "nodes" nodesValue
  nodes <- traverse nodeOf nodeValues
  ensureUnique "node" (map canvasNodeId nodes)
  edgeValues <- case lookupKey "edges" objectValue of
    Nothing -> Right []
    Just found -> asArray "edges" found
  edges <- traverse edgeOf edgeValues
  ensureUnique "edge" (map canvasEdgeId edges)
  let identifiers = Set.fromList (map canvasNodeId nodes)
  mapM_ (checkEdge identifiers) edges
  pure Canvas {canvasNodes = nodes, canvasEdges = edges}

-- | Write a JSON Canvas document. The order of the nodes and the edges is kept, and an optional field
-- is written only when it is present.
encodeCanvas :: Canvas -> Text
encodeCanvas = decodeUtf8 . LBS.toStrict . encode . canvasValue

canvasValue :: Canvas -> Value
canvasValue canvas =
  object
    [ "nodes" .= map nodeValue (canvasNodes canvas)
    , "edges" .= map edgeValue (canvasEdges canvas)
    ]

nodeValue :: CanvasNode -> Value
nodeValue node =
  object
    ( [ "id" .= canvasNodeId node
      , "type" .= canvasNodeType node
      , "x" .= canvasNodeX node
      , "y" .= canvasNodeY node
      , "width" .= canvasNodeWidth node
      , "height" .= canvasNodeHeight node
      ]
        <> optional "color" (canvasNodeColor node)
        <> optional "text" (canvasNodeText node)
        <> optional "file" (canvasNodeFile node)
        <> optional "subpath" (canvasNodeSubpath node)
        <> optional "url" (canvasNodeUrl node)
        <> optional "label" (canvasNodeLabel node)
        <> optional "background" (canvasNodeBackground node)
        <> optional "backgroundStyle" (canvasNodeBackgroundStyle node)
    )

edgeValue :: CanvasEdge -> Value
edgeValue edge =
  object
    ( [ "id" .= canvasEdgeId edge
      , "fromNode" .= canvasEdgeFrom edge
      , "toNode" .= canvasEdgeTo edge
      ]
        <> optional "fromSide" (canvasEdgeFromSide edge)
        <> optional "toSide" (canvasEdgeToSide edge)
        <> optional "fromEnd" (canvasEdgeFromEnd edge)
        <> optional "toEnd" (canvasEdgeToEnd edge)
        <> optional "color" (canvasEdgeColor edge)
        <> optional "label" (canvasEdgeLabel edge)
    )

optional :: Text -> Maybe Text -> [Pair]
optional name = maybe [] (\value -> [K.fromText name .= value])

nodeOf :: Value -> Either Text CanvasNode
nodeOf value = do
  objectValue <- asObject "node" value
  identifier <- requiredText "the canvas node" "id" objectValue
  let subject = "the canvas node " <> identifier
  rejectUnknown subject nodeKeys objectValue
  nodeType <- requiredText subject "type" objectValue
  unlessKnown subject "type" nodeTypes nodeType
  x <- requiredNumber subject "x" objectValue
  y <- requiredNumber subject "y" objectValue
  width <- requiredNumber subject "width" objectValue
  height <- requiredNumber subject "height" objectValue
  color <- optionalText subject "color" objectValue
  nodeText <- optionalText subject "text" objectValue
  file <- optionalText subject "file" objectValue
  subpath <- optionalText subject "subpath" objectValue
  url <- optionalText subject "url" objectValue
  label <- optionalText subject "label" objectValue
  background <- optionalText subject "background" objectValue
  backgroundStyle <- checkedOptionalText subject "backgroundStyle" backgroundStyles objectValue
  pure
    CanvasNode
      { canvasNodeId = identifier
      , canvasNodeType = nodeType
      , canvasNodeX = x
      , canvasNodeY = y
      , canvasNodeWidth = width
      , canvasNodeHeight = height
      , canvasNodeColor = color
      , canvasNodeText = nodeText
      , canvasNodeFile = file
      , canvasNodeSubpath = subpath
      , canvasNodeUrl = url
      , canvasNodeLabel = label
      , canvasNodeBackground = background
      , canvasNodeBackgroundStyle = backgroundStyle
      }

edgeOf :: Value -> Either Text CanvasEdge
edgeOf value = do
  objectValue <- asObject "edge" value
  identifier <- requiredText "the canvas edge" "id" objectValue
  let subject = "the canvas edge " <> identifier
  rejectUnknown subject edgeKeys objectValue
  from <- requiredText subject "fromNode" objectValue
  to <- requiredText subject "toNode" objectValue
  fromSide <- checkedOptionalText subject "fromSide" sides objectValue
  toSide <- checkedOptionalText subject "toSide" sides objectValue
  fromEnd <- checkedOptionalText subject "fromEnd" ends objectValue
  toEnd <- checkedOptionalText subject "toEnd" ends objectValue
  color <- optionalText subject "color" objectValue
  label <- optionalText subject "label" objectValue
  pure
    CanvasEdge
      { canvasEdgeId = identifier
      , canvasEdgeFrom = from
      , canvasEdgeTo = to
      , canvasEdgeFromSide = fromSide
      , canvasEdgeToSide = toSide
      , canvasEdgeFromEnd = fromEnd
      , canvasEdgeToEnd = toEnd
      , canvasEdgeColor = color
      , canvasEdgeLabel = label
      }

checkEdge :: Set.Set Text -> CanvasEdge -> Either Text ()
checkEdge identifiers edge =
  case [nodeId | nodeId <- [canvasEdgeFrom edge, canvasEdgeTo edge], nodeId `Set.notMember` identifiers] of
    nodeId : _ ->
      Left
        ( "the canvas edge "
            <> canvasEdgeId edge
            <> " names the node "
            <> nodeId
            <> ", which the canvas does not hold"
        )
    [] -> Right ()

ensureUnique :: Text -> [Text] -> Either Text ()
ensureUnique what = go Set.empty
  where
    go _ [] = Right ()
    go seen (identifier : rest)
      | identifier `Set.member` seen =
          Left ("the canvas has more than one " <> what <> " named " <> identifier)
      | otherwise = go (Set.insert identifier seen) rest

rejectUnknown :: Text -> [Text] -> KM.KeyMap Value -> Either Text ()
rejectUnknown subject allowed objectValue =
  case [K.toText key | key <- KM.keys objectValue, K.toText key `notElem` allowed] of
    key : _ -> Left (subject <> " has the unknown field " <> key)
    [] -> Right ()

asObject :: Text -> Value -> Either Text (KM.KeyMap Value)
asObject what = \case
  Object objectValue -> Right objectValue
  _ -> Left ("the canvas holds a " <> what <> " that is not an object")

asArray :: Text -> Value -> Either Text [Value]
asArray what = \case
  Array values -> Right (V.toList values)
  _ -> Left ("the canvas " <> what <> " is not an array")

requiredText :: Text -> Text -> KM.KeyMap Value -> Either Text Text
requiredText subject name objectValue = case lookupKey name objectValue of
  Nothing -> Left (subject <> " has no " <> name)
  Just (String value)
    | not (T.null (T.strip value)) -> Right value
    | otherwise -> Left (subject <> " has an empty " <> name)
  Just _ -> Left (subject <> " has a " <> name <> " that is not text")

optionalText :: Text -> Text -> KM.KeyMap Value -> Either Text (Maybe Text)
optionalText subject name objectValue = case lookupKey name objectValue of
  Nothing -> Right Nothing
  Just (String value) -> Right (Just value)
  Just _ -> Left (subject <> " has a " <> name <> " that is not text")

checkedOptionalText :: Text -> Text -> [Text] -> KM.KeyMap Value -> Either Text (Maybe Text)
checkedOptionalText subject name allowed objectValue = do
  found <- optionalText subject name objectValue
  case found of
    Just value -> unlessKnown subject name allowed value >> pure found
    Nothing -> Right Nothing

requiredNumber :: Text -> Text -> KM.KeyMap Value -> Either Text Scientific
requiredNumber subject name objectValue = case lookupKey name objectValue of
  Nothing -> Left (subject <> " has no " <> name)
  Just (Number value) -> Right value
  Just _ -> Left (subject <> " has a " <> name <> " that is not a number")

unlessKnown :: Text -> Text -> [Text] -> Text -> Either Text ()
unlessKnown subject name allowed value
  | value `elem` allowed = Right ()
  | otherwise = Left (subject <> " has the unknown " <> name <> " " <> value)

lookupKey :: Text -> KM.KeyMap Value -> Maybe Value
lookupKey name = KM.lookup (K.fromText name)

topLevelKeys :: [Text]
topLevelKeys = ["nodes", "edges"]

nodeKeys :: [Text]
nodeKeys =
  [ "id"
  , "type"
  , "x"
  , "y"
  , "width"
  , "height"
  , "color"
  , "text"
  , "file"
  , "subpath"
  , "url"
  , "label"
  , "background"
  , "backgroundStyle"
  ]

edgeKeys :: [Text]
edgeKeys =
  [ "id"
  , "fromNode"
  , "toNode"
  , "fromSide"
  , "toSide"
  , "fromEnd"
  , "toEnd"
  , "color"
  , "label"
  ]

nodeTypes :: [Text]
nodeTypes = ["text", "file", "link", "group"]

sides :: [Text]
sides = ["top", "right", "bottom", "left"]

ends :: [Text]
ends = ["none", "arrow"]

backgroundStyles :: [Text]
backgroundStyles = ["cover", "ratio", "repeat"]
