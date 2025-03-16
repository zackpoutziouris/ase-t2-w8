module Queue (Queue, emptyQ, pushQ, popQ) where

data Queue a = Node a (Queue a)
           | EndOfQueue

emptyQ :: Queue a
emptyQ = EndOfQueue

pushQ :: a -> Queue a-> Queue a
pushQ newItem theQueue = Node newItem theQueue

popQ :: Queue a -> Maybe (a,Queue a)
popQ EndOfQueue = Nothing
popQ (Node lastItem EndOfQueue) = Just (lastItem,EndOfQueue)
popQ (Node currentItem restOfQueue) =
    let Just (poppedItem, updatedRestOfQueue) = popQ restOfQueue
     in Just (poppedItem, Node currentItem updatedRestOfQueue)


exampleQ :: Queue Int
exampleQ = pushQ 3 (pushQ 2 (pushQ 1 EndOfQueue))
