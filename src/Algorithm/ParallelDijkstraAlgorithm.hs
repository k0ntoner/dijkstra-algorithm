{-# LANGUAGE BangPatterns #-}

module Algorithm.ParallelDijkstraAlgorithm
  ( getShortestPath
  , initializeNodes
  , createThreadPool
  , submitTask
  ) where

import Control.Concurrent
import Control.Concurrent.Chan
import Control.Concurrent.MVar
import Control.Exception (finally)
import Control.Monad
import Data.Array.IO
import Data.Maybe (catMaybes)
import Data.List (sortOn)
import Text.Printf

import Algorithm.Node
import Algorithm.SynchronizedQueue

type Matrix = [[Int]]
type NodeVar = MVar Node
type Task = IO ()
type ThreadPool = Chan Task

-- === Ініціалізація вузлів ===
initializeNodes :: Int -> IO (IOArray Int NodeVar)
initializeNodes n = do
  arr <- newArray_ (0, n - 1)
  forM_ [0 .. n - 1] $ \i -> do
    let node = if i == 0 then newNode i 0 False else defaultNode i
    mvar <- newMVar node
    writeArray arr i mvar
  return arr

-- === Thread pool ===
createThreadPool :: Int -> IO ThreadPool
createThreadPool n = do
  chan <- newChan
  replicateM_ n $ forkIO $ forever $ readChan chan >>= id
  return chan

submitTask :: ThreadPool -> Task -> IO ()
submitTask = writeChan

-- === Паралельний алгоритм ===
getShortestPath :: Matrix -> IOArray Int NodeVar -> SynchronizedQueue -> ThreadPool -> IO Int
getShortestPath matrix nodes queue pool = do
  let n = length matrix
  done <- newEmptyMVar
  latchVar <- newMVar 0

  push queue 0

  let loop = do
        mIdx <- pop queue
        case mIdx of
          Nothing -> do
            remaining <- readMVar latchVar
            if remaining == 0
              then putMVar done ()
              else threadDelay 100 >> loop

          Just idx -> do
            nodeVar <- readArray nodes idx
            node <- readMVar nodeVar
            if nodeVisited node
              then loop
              else do
                modifyMVar_ latchVar (\c -> return $ c + 1)
                submitTask pool $
                  finally (processNode idx) (modifyMVar_ latchVar (\c -> return $ c - 1))
                loop

      processNode idx = do
        nodeVar <- readArray nodes idx
        modifyMVar_ nodeVar (\n -> return (markNodeVisited n))

        node <- readMVar nodeVar
        let currentDistance = nodeDistance node

        let row = matrix !! idx
        neighbours <- fmap catMaybes $
            forM (zip [0..] row) $ \(i, weight) ->
            if i == idx || weight == maxBound
                then return Nothing
                else do
                targetVar <- readArray nodes i
                changed <- modifyMVar targetVar $ \target -> do
                    let curDist = nodeDistance target
                        newDist = currentDistance + weight
                    if newDist < curDist
                    then do
                        return (updateNodeDistance target newDist, True)
                    else return (target, False)
                return $ if changed then Just i else Nothing

        sorted <- sortOnM (readDistance nodes) neighbours
        forM_ sorted (push queue)


  forkIO loop
  takeMVar done
  lastNodeVar <- readArray nodes (n - 1)
  lastNode <- readMVar lastNodeVar
  return (nodeDistance lastNode)

-- === Допоміжне ===
readDistance :: IOArray Int NodeVar -> Int -> IO Int
readDistance arr i = do
  var <- readArray arr i
  node <- readMVar var
  return (nodeDistance node)

sortOnM :: Ord b => (a -> IO b) -> [a] -> IO [a]
sortOnM f xs = map snd . sortOn fst <$> mapM (\x -> (\k -> (k, x)) <$> f x) xs

nodeDistanceFrom :: Node -> Int
nodeDistanceFrom = nodeDistance
