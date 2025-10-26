module Algorithm.DijkstraAlgorithm
  ( getShortestPath
  ) where

import Algorithm.Node
import Algorithm.Queue
import Data.List (sortOn)
import Data.Maybe (fromJust, isJust)

type Matrix = [[Int]]

getShortestPath :: Matrix -> Int
getShortestPath adjacencyMatrix
  | null adjacencyMatrix = error "Adjacency matrix is empty"
  | head (head adjacencyMatrix) /= 0 = error "The entry point must be 0"
  | otherwise = processAlgorithm adjacencyMatrix initializeNodes emptyQueue
  where
    n = length adjacencyMatrix
    initializeNodes = [ if i == 0
                        then newNode i 0 False
                        else defaultNode i
                      | i <- [0 .. n - 1] ]

processAlgorithm :: Matrix -> [Node] -> Queue Int -> Int
processAlgorithm adjacencyMatrix nodes queue =
  let queue' = push 0 queue
   in loop adjacencyMatrix nodes queue'

loop :: Matrix -> [Node] -> Queue Int -> Int
loop adjacencyMatrix nodes queue
  | isEmpty queue = validateAndReturn nodes
  | otherwise =
      let (maybeIndex, queueAfterPop) = pop queue
       in if not (isJust maybeIndex)
            then validateAndReturn nodes
            else
              let idx = fromJust maybeIndex
                  selectedVector = adjacencyMatrix !! idx
                  (updatedNodes, newNeighbours) = processNeighbours idx selectedVector nodes
                  sortedNeighbours = sortOn nodeDistance newNeighbours
                  newQueue = foldl
                    (\q n -> if not (nodeVisited n)
                               then push (nodeIndex n) q
                               else q)
                    queueAfterPop
                    sortedNeighbours
                  markedNodes = markNodeVisitedAt idx updatedNodes
               in loop adjacencyMatrix markedNodes newQueue

processNeighbours :: Int -> [Int] -> [Node] -> ([Node], [Node])
processNeighbours index selectedVector nodes =
  foldl step (nodes, []) (zip [0..] selectedVector)
  where
    currentDistance = nodeDistance (nodes !! index)
    step (accNodes, neighbours) (i, weight)
      | i == index = (accNodes, neighbours)
      | weight == maxBound = (accNodes, neighbours)
      | otherwise =
          let newDistance = currentDistance + weight
              oldNode = accNodes !! i
              updatedNode =
                if newDistance < nodeDistance oldNode
                   then updateNodeDistance oldNode newDistance
                   else oldNode
              updatedNodes = replace i updatedNode accNodes
           in (updatedNodes, neighbours ++ [updatedNode])

markNodeVisitedAt :: Int -> [Node] -> [Node]
markNodeVisitedAt i nodes =
  replace i (markNodeVisited (nodes !! i)) nodes

replace :: Int -> a -> [a] -> [a]
replace idx newVal xs =
  take idx xs ++ [newVal] ++ drop (idx + 1) xs

validateAndReturn :: [Node] -> Int
validateAndReturn nodes =
  let lastNode = last nodes
   in if not (nodeVisited lastNode)
        then error "Adjacency Matrix doesn't contain shortest path"
        else nodeDistance lastNode
