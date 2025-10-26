module Algorithm.SynchronizedQueue
  ( SynchronizedQueue
  , newQueue
  , push
  , pop
  , isEmpty
  , size
  ) where

import Control.Concurrent.MVar

data SynchronizedQueue = SynchronizedQueue
  { queueArray :: MVar [Int] 
  }

newQueue :: IO SynchronizedQueue
newQueue = do
  arr <- newMVar []
  return $ SynchronizedQueue arr

push :: SynchronizedQueue -> Int -> IO ()
push (SynchronizedQueue arr) val = modifyMVar_ arr $ \xs -> pure (xs ++ [val])

pop :: SynchronizedQueue -> IO (Maybe Int)
pop (SynchronizedQueue arr) = modifyMVar arr $ \xs ->
  case xs of
    [] -> pure ([], Nothing)
    (x:rest) -> pure (rest, Just x)

isEmpty :: SynchronizedQueue -> IO Bool
isEmpty (SynchronizedQueue arr) = null <$> readMVar arr

size :: SynchronizedQueue -> IO Int
size (SynchronizedQueue arr) = length <$> readMVar arr
