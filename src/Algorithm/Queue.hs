module Algorithm.Queue
  ( Queue
  , emptyQueue
  , isEmpty
  , push
  , pop
  , peek
  , contains
  , size
  ) where

data Queue a = Queue [a] [a] deriving (Show, Eq)

emptyQueue :: Queue a
emptyQueue = Queue [] []

isEmpty :: Queue a -> Bool
isEmpty (Queue [] []) = True
isEmpty _             = False

push :: a -> Queue a -> Queue a
push x (Queue front back) = Queue front (x : back)

pop :: Queue a -> (Maybe a, Queue a)
pop (Queue [] [])         = (Nothing, Queue [] [])
pop (Queue [] back)       = pop (Queue (reverse back) [])
pop (Queue (x:xs) back)   = (Just x, Queue xs back)

peek :: Queue a -> Maybe a
peek (Queue [] [])        = Nothing
peek (Queue [] back)      = peek (Queue (reverse back) [])
peek (Queue (x:_) _)      = Just x

contains :: Eq a => a -> Queue a -> Bool
contains val (Queue front back) = val `elem` (front ++ reverse back)

size :: Queue a -> Int
size (Queue front back) = length front + length back
