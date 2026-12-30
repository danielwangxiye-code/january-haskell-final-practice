module BinomialHeaps where

type BinHeap a = [BinTree a]

data BinTree a = Node a Int (BinHeap a)
               deriving (Eq, Ord, Show)

--------------------------------------------------------------
-- PART I

key :: BinTree a -> a
key (Node val _ _)
  = val

rank :: BinTree a -> Int
rank (Node _ val _)
  = val

children :: BinTree a -> [BinTree a]
children (Node _ _ treeList)
  = treeList

combineTrees :: Ord a => BinTree a -> BinTree a -> BinTree a
combineTrees t t'
  | rank1 > rank2 = Node k1 rank1 (Node k2 rank2 children2 : children1)
  | rank2 > rank1 = Node k2 rank2 (Node k1 rank1 children1 : children2)
  | rank1 == rank2 && k2 <= k1 = Node k2 (rank2 + 1) (Node k1 rank1 children1 : children2)
  | otherwise = Node k1 (rank1 + 1) (Node k2 rank2 children2 : children1)
    where
      rank1 = rank t
      rank2 = rank t'
      k1 = key t
      k2 = key t'
      children1 = children t
      children2 = children t'

--------------------------------------------------------------
-- PART II

extractMin :: Ord a => BinHeap a -> a
extractMin treeList
  = minRank
    where
      rankList = map key treeList
      minRank = foldl' min (head rankList) rankList

mergeHeaps :: Ord a => BinHeap a -> BinHeap a -> BinHeap a
mergeHeaps h [] = h
mergeHeaps [] h' = h'
mergeHeaps t1@(t:h) t2@(t':h')
  | rank1 < rank2 = t : mergeHeaps h t2
  | rank2 < rank1 = t' : mergeHeaps t1 h'
  | otherwise = mergeHeaps [combineTrees t t'] (mergeHeaps h h')
    where
      rank1 = rank t
      rank2 = rank t'

insert :: Ord a => a -> BinHeap a -> BinHeap a
insert val heap
  = mergeHeaps [Node val 0 []] heap

deleteMin :: Ord a => BinHeap a -> BinHeap a
deleteMin heap
  = mergeHeaps (remove heap) (reverse children')
  where
    minKey = extractMin heap
    children' = children (head [ t | t <- heap, key t == minKey])
    remove (t:treeList)
      | key t == minKey = treeList
      | otherwise = t : remove treeList


remove :: Eq a => a -> BinHeap a -> BinHeap a
remove
  = undefined

removeMin :: Ord a => BinHeap a -> (BinTree a, BinHeap a)
removeMin
  = undefined

binSort :: Ord a => [a] -> [a]
binSort [] = []
binSort valList
  = deleteMin' (insert' valList)
    where
      insert' [v] = [Node v 0 []]
      insert' (v:valList) = insert v (insert' valList)
      deleteMin' [] = []
      deleteMin' heap = extractMin heap : deleteMin' (deleteMin heap)



--------------------------------------------------------------
-- PART III

toBinary :: BinHeap a -> [Int]
toBinary
  = undefined

binarySum :: [Int] -> [Int] -> [Int]
binarySum
  = undefined

------------------------------------------------------
-- Some sample trees...

t1, t2, t3, t4, t5, t6, t7, t8 :: BinTree Int
-- Note: t7 is the result of merging t5 and t6

-- t1 to t4 appear in Figure 1...
t1 = Node 4 0 []
t2 = Node 1 1 [Node 5 0 []]
t3 = Node 2 2 [Node 8 1 [Node 9 0 []], 
               Node 7 0 []]
t4 = Node 2 3 [Node 3 2 [Node 6 1 [Node 8 0 []], 
                         Node 10 0 []],
               Node 8 1 [Node 9 0 []],
               Node 7 0 []]

-- t5 and t6 are on the left of Figure 2; t7 is on the
-- right
t5 = Node 4 2 [Node 6 1 [Node 8 0 []], 
                         Node 10 0 []]
t6 = Node 2 2 [Node 8 1 [Node 9 0 []], Node 7 0 []]
t7 = Node 2 3 [Node 4 2 [Node 6 1 [Node 8 0 []], Node 10 0 []],
               Node 8 1 [Node 9 0 []], 
               Node 7 0 []]

-- An additional tree...
t8 = Node 12 1 [Node 16 0 []]

------------------------------------------------------
-- Some sample heaps...

h1, h2, h3, h4, h5, h6, h7 :: BinHeap Int
-- Two arbitrary heaps for testing...
h1 = [t2, t7]
h2 = [Node 1 2 [Node 12 1 [Node 16 0 []],
                Node 5 0 []],
      Node 2 3 [Node 4 2 [Node 6 1 [Node 8 0 []],
                          Node 10 0 []],
                Node 8 1 [Node 9 0 []],
                Node 7 0 []]]

-- h3 is shown in Figure 3...
h3 = [t1, t2, t4]

-- Two additional heaps, used below. They are shown
-- in Figure 4(a)...

h4 = [t2, t5]
h5 = [t1, t8]

-- h6 is the result of merging h4 and h5, shown in Figure 4(b)...
h6 = [Node 4 0 [],
      Node 1 3 [Node 4 2 [Node 6 1 [Node 8 0 []],
                          Node 10 0 []],
                Node 12 1 [Node 16 0 []],
                Node 5 0 []]]

-- h7 is shown in Figure 5...
h7 = [Node 4 3 [Node 4 2 [Node 12 1 [Node 16 0 []],
                          Node 5 0 []],
                Node 6 1 [Node 8 0 []],
                Node 10 0 []]]



