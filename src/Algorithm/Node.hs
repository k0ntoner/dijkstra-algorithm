module Algorithm.Node
  ( Node(..)
  , newNode
  , defaultNode
  , updateNodeDistance
  , markNodeVisited
  ) where

data Node = Node
  { nodeIndex    :: Int
  , nodeDistance :: Int
  , nodeVisited  :: Bool
  } deriving (Eq, Show)

newNode :: Int -> Int -> Bool -> Node
newNode i d v = Node { nodeIndex = i, nodeDistance = d, nodeVisited = v }

defaultNode :: Int -> Node
defaultNode i = Node { nodeIndex = i, nodeDistance = maxBound, nodeVisited = False }

updateNodeDistance :: Node -> Int -> Node
updateNodeDistance node newDist = node { nodeDistance = newDist }

markNodeVisited :: Node -> Node
markNodeVisited node = node { nodeVisited = True }
