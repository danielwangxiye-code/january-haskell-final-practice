{-# OPTIONS_GHC -Wno-type-defaults #-}

-- Test harness for the binomial-heap coursework.
--
-- Usage:
--   1. Save your completed solution as BinomialHeaps.hs.
--   2. Add this line near the top of that file if necessary:
--        module BinomialHeaps where
--   3. Run:
--        runghc tests.hs
--
-- This file uses only base GHC libraries; no HUnit or QuickCheck is needed.

import BinomialHeaps
import Data.List (sort)
import Control.Monad (forM_)
import System.Exit (exitFailure)

--------------------------------------------------------------------------------
-- Small test framework

assert :: String -> Bool -> IO ()
assert name condition =
  if condition
    then putStrLn ("PASS: " ++ name)
    else do
      putStrLn ("FAIL: " ++ name)
      exitFailure

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual name expected actual =
  if expected == actual
    then putStrLn ("PASS: " ++ name)
    else do
      putStrLn ("FAIL: " ++ name)
      putStrLn ("  expected: " ++ show expected)
      putStrLn ("  actual:   " ++ show actual)
      exitFailure

--------------------------------------------------------------------------------
-- Helpers for invariant and multiset testing

valuesTree :: BinTree a -> [a]
valuesTree (Node x _ cs) = x : concatMap valuesTree cs

valuesHeap :: BinHeap a -> [a]
valuesHeap = concatMap valuesTree

-- A valid binomial tree has rank r, exactly 2^r nodes, and child ranks
-- r-1, r-2, ..., 0.  It also satisfies the min-heap property.
validTree :: Ord a => BinTree a -> Bool
validTree (Node x r cs) =
  r >= 0
    && length cs == r
    && map rank cs == [r - 1, r - 2 .. 0]
    && all (>= x) (map key cs)
    && all validTree cs
    && length (valuesTree (Node x r cs)) == 2 ^ r

validHeap :: Ord a => BinHeap a -> Bool
validHeap h =
  map rank h == sort (map rank h)
    && all validTree h
    && length (map rank h) == length (sort (map rank h))

sameElements :: Ord a => [a] -> [a] -> Bool
sameElements xs ys = sort xs == sort ys

--------------------------------------------------------------------------------
-- Tests

main :: IO ()
main = do
  putStrLn "Running binomial-heap test cases..."
  putStrLn ""

  -- PART I: selectors
  assertEqual "key t1" 4 (key t1)
  assertEqual "key t4" 2 (key t4)
  assertEqual "rank t1" 0 (rank t1)
  assertEqual "rank t4" 3 (rank t4)
  assertEqual "children t1" [] (children t1)
  assertEqual "children t2" [Node 5 0 []] (children t2)
  assertEqual "children t3" [Node 8 1 [Node 9 0 []], Node 7 0 []] (children t3)

  -- Combining equal-rank trees.  This is the exact example in the handout.
  assertEqual "combineTrees t5 t6" t7 (combineTrees t5 t6)
  assertEqual "combineTrees t6 t5" t7 (combineTrees t6 t5)
  assert "combined tree is valid" (validTree (combineTrees t5 t6))

  -- PART II: extraction
  assertEqual "extractMin h3" 1 (extractMin h3)
  assertEqual "extractMin h1" 1 (extractMin h1)
  assertEqual "extractMin h5" 4 (extractMin h5)
  assertEqual "extractMin singleton" 4 (extractMin [t1])

  -- Merging: exact expected result from the handout, plus invariants.
  assertEqual "mergeHeaps h4 h5" h6 (mergeHeaps h4 h5)
  assertEqual "mergeHeaps empty left" h4 (mergeHeaps [] h4)
  assertEqual "mergeHeaps empty right" h4 (mergeHeaps h4 [])
  assert "mergeHeaps h1 h2 is valid" (validHeap (mergeHeaps h1 h2))
  assert "merge preserves elements" $
    sameElements (valuesHeap (mergeHeaps h1 h2)) (valuesHeap h1 ++ valuesHeap h2)

  -- Insertion
  assertEqual "insert into empty" [Node 4 0 []] (insert 4 [])
  assert "insert preserves elements" $
    sameElements (valuesHeap (insert 11 h3)) (11 : valuesHeap h3)
  assert "insert result is valid" (validHeap (insert 11 h3))
  assert "insert minimum is visible" (extractMin (insert 0 h3) == 0)

  -- Delete-min: exact handout example and repeated deletion.
  assertEqual "deleteMin h6" h7 (deleteMin h6)
  assert "deleteMin preserves validity" (validHeap (deleteMin h6))
  assert "deleteMin removes exactly one element" $
    sameElements (valuesHeap (deleteMin h6) ++ [extractMin h6]) (valuesHeap h6)

  let sortedH3 = binSort (valuesHeap h3)
  assertEqual "binSort values from h3" [1, 2, 3, 4, 5, 6, 7, 8, 8, 9, 10] sortedH3
  assertEqual "binSort empty" ([] :: [Int]) (binSort [])
  assertEqual "binSort duplicates and negatives" [-2, -2, 0, 3, 3, 5]
    (binSort [3, -2, 5, 3, 0, -2])
  assert "binSort is sorted" (let xs = binSort [7, 1, 9, 1, 4, 2] in xs == sort xs)

  -- remove: test one occurrence, absent values, and element preservation.
  let removed5 = remove 5 h3
  assert "remove 5 removes one occurrence" $
    sort (valuesHeap removed5) == sort (deleteFirst 5 (valuesHeap h3))
  assert "remove result is valid" (validHeap removed5)
  assertEqual "remove absent value" h3 (remove 999 h3)

  -- removeMin should return the minimum tree and the remaining valid heap.
  let (minTree, remaining) = removeMin h3
  assertEqual "removeMin h3 tree key" 1 (key minTree)
  assert "removeMin h3 returns valid remainder" (validHeap remaining)
  assert "removeMin removes one whole tree" $
    sameElements (valuesHeap remaining ++ valuesTree minTree) (valuesHeap h3)

  -- PART III: binary heap counting.
  assertEqual "toBinary empty" [] (toBinary [])
  assertEqual "toBinary h2" [1, 1, 0, 0] (toBinary h2)
  assertEqual "toBinary h3" [1, 1, 0, 1] (toBinary h3)
  assertEqual "toBinary h5" [1, 0, 1] (toBinary h5)
  assertEqual "toBinary h6" [1, 0, 0, 0, 0] (toBinary h6)

  -- Binary addition.  Lists are most-significant bit first.
  assertEqual "binarySum 0 + 0" [0] (binarySum [0] [0])
  assertEqual "binarySum 1 + 1" [1, 0] (binarySum [1] [1])
  assertEqual "binarySum 3 + 5" [1, 0, 0] (binarySum [1, 1] [1, 0, 1])
  assertEqual "binarySum h4 + h5" [1, 0, 0, 1] $
    binarySum (toBinary h4) (toBinary h5)
  assertEqual "binarySum h4 + h5 matches merge" (toBinary h6) $
    binarySum (toBinary h4) (toBinary h5)
  assertEqual "binarySum h1 + h2 matches merge" (toBinary (mergeHeaps h1 h2)) $
    binarySum (toBinary h1) (toBinary h2)

  putStrLn ""
  putStrLn "All binomial-heap tests passed."

--------------------------------------------------------------------------------
-- Delete one occurrence from a list, used only to specify remove's expected
-- multiset behaviour without depending on the implementation.

deleteFirst :: Eq a => a -> [a] -> [a]
deleteFirst _ [] = []
deleteFirst y (x:xs)
  | x == y    = xs
  | otherwise = x : deleteFirst y xs