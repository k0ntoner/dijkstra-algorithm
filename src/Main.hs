{-# LANGUAGE BangPatterns #-}

module Main where

import qualified Algorithm.DijkstraAlgorithm as Single
import qualified Algorithm.ParallelDijkstraAlgorithm as Parallel
import Algorithm.SynchronizedQueue (newQueue)
import Control.Monad (replicateM_)
import System.Random (mkStdGen, randomRs)
import Data.Time.Clock (getCurrentTime, diffUTCTime)
import Text.Printf (printf)
import Control.DeepSeq (force)
import Control.Exception (evaluate)

type Matrix = [[Int]]

main :: IO ()
main = do
  let size = 300
      minWeight = 10
      maxWeight = 99
      numThreads = 8

  adjacencyMatrix <- generateDenseGraph size minWeight maxWeight
  evaluate (force adjacencyMatrix)
  putStrLn $ printf "Adjacency matrix: %dx%d" size size

  -- === Single thread Dijkstra ===
  start1 <- getCurrentTime
  let shortestPathSingle = Single.getShortestPath adjacencyMatrix
  end1 <- getCurrentTime
  putStrLn $ printf "SingleThread: %d (%.3f ms)"
    shortestPathSingle (realToFrac (diffUTCTime end1 start1) * 1000 :: Double)

  -- === Parallel Dijkstra ===
  queue <- newQueue
  nodesArray <- Parallel.initializeNodes size
  pool <- Parallel.createThreadPool numThreads

  start2 <- getCurrentTime
  shortestPathParallel <- Parallel.getShortestPath adjacencyMatrix nodesArray queue pool
  end2 <- getCurrentTime

  putStrLn $ printf "MultiThread: %d (%.3f ms)"
    shortestPathParallel (realToFrac (diffUTCTime end2 start2) * 1000 :: Double)

-- === Graph generator ===
generateDenseGraph :: Int -> Int -> Int -> IO Matrix
generateDenseGraph size minW maxW = do
  let gen = mkStdGen 42
      values = randomRs (minW, maxW) gen :: [Int]
      rows = take (size * size) values
  return
    [ [ if i == j then 0 else rows !! (i * size + j)
      | j <- [0 .. size - 1] ]
    | i <- [0 .. size - 1] ]
