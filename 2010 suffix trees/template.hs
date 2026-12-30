data SuffixTree = Leaf Int | Node [(String, SuffixTree)] 
                deriving (Eq, Show)

------------------------------------------------------

isPrefix :: String -> String -> Bool
isPrefix str1 str2
  = take (length str1) str2 == str1

removePrefix :: String -> String -> String
removePrefix str1 str2
--Pre: s is a prefix of s'
  = drop (length str1) str2

suffixes :: [a] -> [[a]]
suffixes list
  = take (length list) (iterate tail list)

isSubstring :: String -> String -> Bool
isSubstring str1 str2
  = length [ 1 | str <- suffixes str2, isPrefix str1 str] /= 0

findSubstrings :: String -> String -> [Int]
findSubstrings str1 str2
  = [ index | index <- [0..(length (suffixes str2) - 1)] , isPrefix str1 ((suffixes str2) !! index)]

------------------------------------------------------

getIndices :: SuffixTree -> [Int]
getIndices (Leaf val) = [val]
getIndices (Node list) = concatMap (\l -> getIndices (snd l)) list

partition :: Eq a => [a] -> [a] -> ([a], [a], [a])
partition str1 str2
  = (commom, drop len str1, drop len str2)
    where
      commom = [ str1 !! index | index <- [0..(min (length str1) (length str2) - 1)], take (index + 1) str1 == take (index + 1) str2]
      len = length commom

findSubstrings' :: String -> SuffixTree -> [Int]
findSubstrings' [] (Leaf num) = [num]
findSubstrings' [] (Node list) = concatMap (\l -> findSubstrings' [] (snd l)) list
findSubstrings' subStr (Node list) = concat [ findSubstrings' (removePrefix str subStr) subTree | (str, subTree) <- list, isPrefix str subStr || isPrefix subStr str]
findSubstrings' _ _ = []


------------------------------------------------------

insert :: (String, Int) -> SuffixTree -> SuffixTree
insert (str, num)
  = insert' str 
    where
      insert' suffix (Node []) = Node [(suffix, Leaf num)]
      insert' suffix (Leaf number) = Node [("", Leaf number),(suffix, Leaf num)]
      insert' suffix (Node list)
        | parse == [] = Node ([(suffix, Leaf num)] ++ list)
        | remaining2 == [] = Node ([(common, insert' remaining1 tree)] ++ noCommon)
        | otherwise = Node ([(common, Node ([(remaining1, Leaf num), (remaining2, tree)]))] ++ noCommon)
          where
            parse = [ (r1, r2, tree, common) | (subStr, tree) <- list, let (common, r1, r2) = partition suffix subStr, common /= []]
            (remaining1, remaining2, tree, common) = head parse
            noCommon = [ (subStr, tree) | (subStr, tree) <- list, let (common, r1, r2) = partition suffix subStr, common == []]


-- This function is given
buildTree :: String -> SuffixTree 
buildTree s
  = foldl (flip insert) (Node []) (zip (suffixes s) [0..])

------------------------------------------------------
-- Part IV

longestRepeatedSubstring :: SuffixTree -> String
longestRepeatedSubstring 
  = undefined

------------------------------------------------------
-- Example strings and suffix trees...

s1 :: String
s1 
  = "banana"

s2 :: String
s2 
  = "mississippi"

t1 :: SuffixTree
t1 
  = Node [("banana", Leaf 0), 
          ("a", Node [("na", Node [("na", Leaf 1), 
                                   ("", Leaf 3)]), 
                     ("", Leaf 5)]), 
          ("na", Node [("na", Leaf 2), 
                       ("", Leaf 4)])]

t2 :: SuffixTree
t2 
  = Node [("mississippi", Leaf 0), 
          ("i", Node [("ssi", Node [("ssippi", Leaf 1), 
                                    ("ppi", Leaf 4)]), 
                      ("ppi", Leaf 7), 
                      ("", Leaf 10)]), 
          ("s", Node [("si", Node [("ssippi", Leaf 2), 
                                   ("ppi", Leaf 5)]), 
                      ("i", Node [("ssippi", Leaf 3), 
                                  ("ppi", Leaf 6)])]), 
          ("p", Node [("pi", Leaf 8), 
                      ("i", Leaf 9)])]


