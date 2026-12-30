-- cd 2017
-- cabal test --test-show-details=direct
-- cabal test --test-options="2"               -- Part II
-- cabal test --test-options="gain --all"      -- all failures for gain
-- cabal repl                                  -- :r after saving 2017.hs
module Main where

import Runner
import Solution

main :: IO ()
main = run
  [ ("1","allSame",sameTests)
  , ("1","remove",removeTests)
  , ("1","lookUpAtt",lookupTests)
  , ("1","removeAtt",removeAttTests)
  , ("1","addToMapping",mappingTests)
  , ("1","buildFrequencyTable",frequencyTests)
  , ("2","nodes",nodeTests)
  , ("2","evalTree",evalTests)
  , ("3","partitionData",partitionTests)
  , ("3","buildTree",treeTests)
  , ("4","entropy",entropyTests)
  , ("4","gain",gainTests)
  , ("4","bestGainAtt",bestTests)
  , ("4","buildTree",optimisedTests)
  ]

-- Part I. Reorder columns and include overlapping attribute domains.
sameTests :: [Test]
sameTests =
  [ check "[]" True (allSame ([] :: [Bool]))
  , check "[9,9,9]" True (allSame [9,9,9 :: Int])
  , check "abc" False (allSame "abc")
  , check "singleton" True (allSame ["only"])
  , check "equal lists" True (allSame ["ab","ab"])
  , check "late difference" False (allSame (replicate 80 'a' ++ "b"))
  ] ++
  [ check (show xs) (not (elem 'a' xs && elem 'b' xs)) (allSame xs)
  | n <- [2..5], xs <- sequence (replicate n "ab") ]

removeTests :: [Test]
removeTests =
  [ check "empty" [] (remove (6::Int) ([] :: [(Int,Char)]))
  , check "middle" [(3,'a'),(7,'a')] (remove 1 pairs)
  , check "absent" pairs (remove 6 pairs)
  , check "first" [(1,'b'),(7,'a')] (remove 3 pairs)
  , check "last" [(3,'a'),(1,'b')] (remove 7 pairs)
  , check "only" [] (remove "test" [("test",False)])
  , check "key also appears as value" [('b','a')] (remove 'a' [('a','c'),('b','a')])
  ]
  where pairs = [(3,'a'),(1,'b'),(7,'a')] :: [(Int,Char)]

-- All cells of both supplied layouts, plus small non-weather examples.
cells :: [(String,Header,Row,Int,AttName,AttValue)]
cells =
  [ (label ++ " row " ++ show i ++ " " ++ name,h,row,j,name,value)
  | (label,(h,rows)) <- [("table",fishingData),("table'",fishingData'),
                         ("bits",bits "0110"),("single",([wind],[["calm"]]))]
  , (i,row) <- zip [0::Int ..] rows
  , (j,((name,_),value)) <- zip [0..] (zip h row) ]

lookupTests, removeAttTests :: [Test]
lookupTests =
  [ check label value (lookUpAtt name h row) | (label,h,row,_,name,value) <- cells ]
removeAttTests =
  [ check label (take j row ++ drop (j+1) row) (removeAtt name h row)
  | (label,h,row,j,name,_) <- cells ]

mappingTests :: [Test]
mappingTests =
  [ unordered "empty" [(1,"a")] (addToMapping (1::Int,'a') [])
  , unordered "new key" [(2,"b"),(1,"a")] (addToMapping (1::Int,'a') [(2,"b")])
  , unordered "prepend" [(2,"b"),(5,"abcd")] (addToMapping (5::Int,'a') [(2,"b"),(5,"bcd")])
  , unordered "retain duplicate values" [('a',"xx")] (addToMapping ('a','x') [('a',"x")])
  , unordered "existing empty list" [("x",[True]),("y",[False])]
      (addToMapping ("x",True) [("x",[]),("y",[False])])
  , unordered "middle key" [('a',"pq"),('b',"zyx"),('c',"")]
      (addToMapping ('b','z') [('a',"pq"),('b',"yx"),('c',"")])
  , unordered "values are rows" [("x",[["new"],["old"]])]
      (addToMapping ("x",["new"]) [("x",[["old"]])])
  ]

frequencyTests :: [Test]
frequencyTests =
  [ unordered (label ++ " " ++ name) (zip values counts) (buildFrequencyTable att ds)
  | (label,ds) <- [("table",fishingData),("table'",fishingData'),("reversed",(header,reverse table))]
  , (att@(name,values),counts) <- [(outlook,[5,4,5]),(temp,[4,6,4]),(humidity,[7,7]),
                                  (wind,[6,8]),(result,[9,5])] ] ++
  [ unordered "no header or rows" [("sunny",0),("overcast",0),("rainy",0)]
      (buildFrequencyTable outlook ([],[]))
  , unordered "empty with header" [("good",0),("bad",0)] (buildFrequencyTable result (header,[]))
  , unordered "missing value" [("good",4),("bad",0)] (buildFrequencyTable result overcastData)
  , unordered "singleton" [("hot",1),("mild",0),("cool",0)]
      (buildFrequencyTable temp (header,take 1 table))
  , unordered "overlapping domains" [("0",3),("1",1)] (buildFrequencyTable target (bits "0100"))
  ]

-- Part II. The classifier is not needed to evaluate a tree.
nodeTests :: [Test]
nodeTests =
  [ check "Null" 0 (nodes Null)
  , check "Leaf" 1 (nodes (Leaf "good"))
  , check "fig1" 18 (nodes fig1)
  , check "fig2" 8 (nodes fig2)
  , check "two Null branches" 1 (nodes (Node "x" [("a",Null),("b",Null)]))
  , check "repeated leaves" 3 (nodes (Node "x" [("a",Leaf "y"),("b",Leaf "y")]))
  , check "missing branch" 3 (nodes sparseTree)
  , check "deep tree" 41 (nodes (foldr layer (Leaf "end") [1..40::Int]))
  ]
  where layer i t = Node (show i) [("a",Null),("b",t)]

evalTests :: [Test]
evalTests =
  [ check "Null" "" (evalTree Null [] [])
  , check "Leaf" "hello" (evalTree (Leaf "hello") [] [])
  , check "ignore supplied classification" "bad"
      (evalTree fig1 header ["sunny","hot","high","calm","good"])
  , check "different traversal order" "good"
      (evalTree fig2 [wind,humidity,temp,outlook] ["calm","high","mild","rainy"])
  ] ++
  [ check (name ++ " " ++ label ++ " row " ++ show i) expected (evalTree tree h row)
  | (name,tree) <- [("fig1",fig1),("fig2",fig2)]
  , (label,h,rows) <- [("table",header,table),("table'",header',table'),
                       ("inputs only",take 4 header,map (take 4) table)]
  , (i,(row,expected)) <- zip [0::Int ..] (zip rows (map last table)) ] ++
  -- All 36 possible weather records, including both null paths in Figure 1.
  [ check (name ++ " " ++ unwords row) expected (evalTree tree (take 4 header) row)
  | row@[o,t,h,w] <- sequence (map snd (take 4 header))
  , let simple = case o of
          "sunny" -> if h == "high" then "bad" else "good"
          "rainy" -> if w == "windy" then "bad" else "good"
          _ -> "good"
        complex = case (o,t,h) of
          ("sunny","hot",_) -> "bad"
          ("sunny","cool",_) -> "good"
          ("rainy","hot",_) -> ""
          ("rainy","cool","high") -> ""
          ("rainy","mild","normal") -> "good"
          _ -> simple
  , (name,tree,expected) <- [("fig1",fig1,complex),("fig2",fig2,simple)] ]

-- Part III. Each bit string gives the four labels for inputs 00,01,10,11.
-- Both inputs and the classifier share the same values. The classifier
-- sits in the middle so deleting the first matching value is unsafe.
leftBit, rightBit, target :: Attribute
leftBit  = ("L",["0","1"])
rightBit = ("R",["0","1"])
target   = ("class",["0","1"])

bits :: String -> DataSet
bits labels = ([leftBit,target,rightBit],
  [[l,[c],r] | ((l,r),c) <- zip [("0","0"),("0","1"),("1","0"),("1","1")] labels])

patterns :: [String]
patterns = sequence (replicate 4 "01")

sunnyData, overcastData, rainyData, sparse :: DataSet
sunnyData = lookUp "sunny" outlookPartition
overcastData = lookUp "overcast" outlookPartition
rainyData = lookUp "rainy" outlookPartition
sparse = ([result,temp],[["good","cool"],["bad","hot"]])

sparseTree :: DecisionTree
sparseTree = Node "temp" [("hot",Leaf "bad"),("mild",Null),("cool",Leaf "good")]

partitionTests :: [Test]
partitionTests =
  [ check "outlookPartition" outlookPartition (partitionData fishingData outlook)
  , check "empty table" [("windy",([result],[])),("calm",([result],[]))]
      (partitionData ([wind,result],[]) wind)
  , check "unseen value, last column"
      [("hot",([result],[["bad"]])),("mild",([result],[])),("cool",([result],[["good"]]))]
      (partitionData sparse temp)
  , check "middle column"
      [("windy",([outlook,result],[["sunny","bad"],["rainy","good"]])),
       ("calm",([outlook,result],[["overcast","good"]]))]
      (partitionData ([outlook,wind,result],[["sunny","windy","bad"],
        ["overcast","calm","good"],["rainy","windy","good"]]) wind)
  ] ++
  [ check ("L " ++ code)
      [("0",([target,rightBit],[[[a],"0"],[[b],"1"]])),
       ("1",([target,rightBit],[[[c],"0"],[[d],"1"]]))]
      (partitionData (bits code) leftBit) | code@[a,b,c,d] <- patterns ] ++
  [ check ("R " ++ code)
      [("0",([leftBit,target],[["0",[a]],["1",[c]]])),
       ("1",([leftBit,target],[["0",[b]],["1",[d]]]))]
      (partitionData (bits code) rightBit) | code@[a,b,c,d] <- patterns ]

-- Expected shapes for two-input data, independent of partitionData.
twoLevels :: String -> String -> Char -> Char -> Char -> Char -> DecisionTree
twoLevels root child a b c d
  | a == b && b == c && c == d = Leaf [a]
  | otherwise = Node root [("0",pair a b),("1",pair c d)]
  where
    pair x y
      | x == y = Leaf [x]
      | otherwise = Node child [("0",Leaf [x]),("1",Leaf [y])]

lastInput :: AttSelector
lastInput (h,_) classifier = last (filter (/= classifier) h)

treeTests :: [Test]
treeTests =
  [ check "empty" Null (buildTree ([],[]) result nextAtt)
  , check "empty table" Null (buildTree (header,[]) result nextAtt)
  , check "only classifier" (Leaf "bad") (buildTree ([result],[["bad"]]) result nextAtt)
  , check "pure rows" (Leaf "good") (buildTree overcastData result nextAtt)
  , check "missing branch, classifier first" sparseTree (buildTree sparse result nextAtt)
  , check "fig1" fig1 (buildTree fishingData result nextAtt)
  , check "fig1 with result second" fig1 (buildTree fishingData' result nextAtt)
  , check "reversed rows" fig1 (buildTree (header,reverse table) result nextAtt)
  ] ++
  [ check ("nextAtt " ++ code) (twoLevels "L" "R" a b c d)
      (buildTree (bits code) target nextAtt) | code@[a,b,c,d] <- patterns ] ++
  [ check ("lastInput " ++ code) (twoLevels "R" "L" a c b d)
      (buildTree (bits code) target lastInput) | code@[a,b,c,d] <- patterns ]

-- Part IV. Known entropies for a binary class among four records.
fourEntropy :: String -> Double
fourEntropy code = [0,0.8112781244591328,1,0.8112781244591328,0] !! length (filter (=='1') code)

-- Each split produces two equally sized pairs. A mixed pair contributes
-- half a bit of conditional entropy, a pure pair contributes zero.
splits :: [(String,Double,Double)]
splits =
  [ (code, h - mixed a b - mixed c d, h - mixed a c - mixed b d)
  | code@[a,b,c,d] <- patterns, let h = fourEntropy code ]
  where mixed x y = if x == y then 0 else 0.5

entropyTests :: [Test]
entropyTests =
  [ close (label ++ " " ++ fst att) expected (entropy ds att)
  | (label,ds) <- [("table",fishingData),("table'",fishingData')]
  , (att,expected) <- [(result,0.9402859586706309),(temp,1.5566567074628228),
                       (humidity,1),(wind,0.9852281360342515),(outlook,1.5774062828523454)] ] ++
  [ close "empty" 0 (entropy (header,[]) result)
  , close "singleton" 0 (entropy (header,take 1 table) result)
  , close "sunny" 0.9709505944546686 (entropy sunnyData result)
  , close "overcast" 0 (entropy overcastData result)
  , close "rainy" 0.9709505944546686 (entropy rainyData result)
  , close "zero count" 1 (entropy sparse temp)
  , close "three equal classes" (logBase 2 3) (entropy threeClasses temp)
  ] ++
  [ close code (fourEntropy code) (entropy (bits code) target) | code <- patterns ]

threeClasses :: DataSet
threeClasses = ([temp,outlook],[["cool","sunny"],["hot","rainy"],["mild","overcast"]])

gainTests :: [Test]
gainTests =
  [ close (label ++ " " ++ fst att) expected (gain ds att result)
  | (label,ds) <- [("table",fishingData),("table'",fishingData'),("reversed",(header,reverse table))]
  , (att,expected) <- [(outlook,0.2467498197744391),(temp,0.029222565658954647),
                       (humidity,0.15183550136234136),(wind,0.04812703040826927)] ] ++
  [ close "unused temp value" 1 (gain sparse temp result)
  , close "pure classification" 0 (gain overcastData wind result)
  , close "sunny humidity" 0.9709505944546686 (gain sunnyData humidity result)
  , close "rainy wind" 0.9709505944546686 (gain rainyData wind result)
  , close "three-class perfect split" (logBase 2 3) (gain threeClasses outlook temp)
  ] ++
  [ close (fst att ++ " " ++ code) expected (gain (bits code) att target)
  | (code,l,r) <- splits, (att,expected) <- [(leftBit,l),(rightBit,r)] ]

bestTests :: [Test]
bestTests =
  [ check "fishingData" outlook (bestGainAtt fishingData result)
  , check "classifier second" outlook (bestGainAtt fishingData' result)
  , check "outlook last" outlook (bestGainAtt (reverse header,map reverse table) result)
  , check "sunny" humidity (bestGainAtt sunnyData result)
  , check "rainy" wind (bestGainAtt rainyData result)
  , check "one candidate" temp (bestGainAtt sparse result)
  , check "three classes" outlook (bestGainAtt threeClasses temp)
  ] ++
  [ check code True (elem (bestGainAtt (bits code) target) winners)
  | (code,l,r) <- splits
  , let winners = [att | (att,g) <- [(leftBit,l),(rightBit,r)], g == max l r] ]

optimisedTests :: [Test]
optimisedTests =
  [ check "bestGainAtt fig2" fig2 (buildTree fishingData result bestGainAtt)
  , check "bestGainAtt classifier second" fig2 (buildTree fishingData' result bestGainAtt)
  , check "bestGainAtt reversed columns" fig2
      (buildTree (reverse header,map reverse table) result bestGainAtt)
  , check "bestGainAtt unused branch" sparseTree (buildTree sparse result bestGainAtt)
  , check "bestGainAtt three classes"
      (Node "outlook" [("sunny",Leaf "cool"),("overcast",Leaf "mild"),("rainy",Leaf "hot")])
      (buildTree threeClasses temp bestGainAtt)
  ]
