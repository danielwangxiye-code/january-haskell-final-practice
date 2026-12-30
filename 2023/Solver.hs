module Solver where

import Data.List
import Data.Char

import WordData
import Clues
import Examples
import Data.Char (toLower)
import Types (ParseTree(Synonym, Anagram, Reversal, Insertion, Charade), Solution, Clue, Parse, showSolutions)
import WordData (synonyms, envelopeIndicators, afterIndicators, beforeIndicators)


------------------------------------------------------
-- Part I

punctuation :: String
punctuation 
  = "';.,-!?"

cleanUp :: String -> String
cleanUp str
  = map toLower [s | s <- str, not (s `elem` punctuation)]

split2 :: [a] -> [([a], [a])]
split2 list
  = map (\len -> splitAt len list) [1..(length list - 1)]

split3 :: [a] -> [([a], [a], [a])]
split3 list
  = concat [map (\(l', r') -> (l, l', r')) (([], r) : split2 r) | (l, r) <- split2 list]  

uninsert :: [a] -> [([a], [a])]
uninsert list
  = [(m, l ++ r) | (l, m, r) <- split3 list, length m /= 0]

--Uncomment these functions when you have defined the above.
split2M :: [a] -> [([a], [a])]
split2M xs
  = sxs ++ [(y, x) | (x, y) <- sxs] 
  where
    sxs = split2 xs

split3M :: [a] -> [([a], [a], [a])]
split3M xs
  = sxs ++ [(z, y, x) | (x, y, z) <- sxs]
  where
    sxs = split3 xs


------------------------------------------------------
-- Part II

matches :: String -> ParseTree -> Bool
matches s (Synonym s') = s `elem` synonyms s'
matches s (Anagram _ s') = sort s == sort s'
matches s (Reversal _ t) = matches (reverse s) t
matches s (Insertion _ t1 t2) = any (\(s1, s2) -> matches s1 t1 && matches s2 t2) (uninsert s)
matches s (Charade _ t1 t2) = any (\(s1, s2) -> matches s1 t1 && matches s2 t2) (split2 s)

evaluate :: Parse -> Int -> [String]
evaluate (def, _, tree) len
  = [s | s <- synonyms (unwords def), matches s tree && length s == len]

------------------------------------------------------
-- Part III

-- Given...
parseWordplay :: [String] -> [ParseTree]
parseWordplay ws
  = concat [parseSynonym ws,
            parseAnagram ws,
            parseReversal ws,
            parseInsertion ws,
            parseCharade ws]
    
parseSynonym :: [String] -> [ParseTree]
parseSynonym str
  | [] <- synonyms (unwords str) = []
  | otherwise = [Synonym (unwords str)]

parseAnagram :: [String] -> [ParseTree]
parseAnagram str
  = [Anagram l (concat r) | (l, r) <- split2M str, unwords l `elem` anagramIndicators]

parseReversal :: [String] -> [ParseTree]
parseReversal str
  = concat [parse l r | (l, r) <- split2M str, unwords l `elem` reversalIndicators]
    where
      parse l' r' = [Reversal l' t | t <- parseWordplay r']

parseInsertion :: [String] -> [ParseTree]
parseInsertion str
  = concat ([combine ws (parseWordplay arg) (parseWordplay arg') | (arg, ws, arg') <- split3 str, unwords ws `elem` insertionIndicators] ++ [combine ws (parseWordplay arg') (parseWordplay arg) | (arg, ws, arg') <- split3 str, unwords ws `elem` envelopeIndicators])
    where
      combine indicator left right = [Insertion indicator l r | l <- left, r <- right]

parseCharade :: [String] -> [ParseTree]
parseCharade str
  = concat ([combine ws (parseWordplay arg) (parseWordplay arg') | (arg, ws, arg') <- split3 str, unwords ws `elem` beforeIndicators] ++ [combine ws (parseWordplay arg') (parseWordplay arg) | (arg, ws, arg') <- split3 str, unwords ws `elem` afterIndicators])
    where
      combine indicator left right = [Charade indicator l r | l <- left, r <- right]

-- Given...
parseClue :: Clue -> [Parse]
parseClue clue@(s, n)
  = parseClueText (words (cleanUp s))

parseClueText :: [String] -> [Parse]
parseClueText
  = undefined

solve :: Clue -> [Solution]
solve 
  = undefined


------------------------------------------------------
-- Some additional test functions

-- Returns the solution(s) to the first k clues.
-- The nub removes duplicate solutions arising from the
-- charade parsing rule.
solveAll :: Int -> [[String]]
solveAll k
  = map (nub . map getSol . solve . (clues !!)) [0..k-1]

getSol :: Solution -> String
getSol (_, _, sol) = sol

showAll
  = mapM_ (showSolutions . solve . (clues !!)) [0..23]


