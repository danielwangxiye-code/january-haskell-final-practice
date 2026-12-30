-- 在 2014 文件夹里运行 cabal test
-- 按部分运行：cabal test --test-options="1"
-- 按函数运行：cabal test --test-options="accepts"
-- 显示各部分成绩：cabal test --test-show-details=direct
module Main where

import Solution
import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM, unless, when)
import Data.List (nub, sort)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.Timeout (timeout)

-- Keep the message lazy so each undefined function fails independently.
type Test = (String, String)

check :: (Eq a, Show a) => String -> a -> a -> Test
check name expected actual =
  (name, if expected == actual then ""
         else "expected " ++ show expected ++ ", got " ++ show actual)

unordered :: (Ord a, Show a) => String -> [a] -> [a] -> Test
unordered name xs ys = check name (sort xs) (sort ys)

part1 :: [Test]
part1 =
  [ check "lookUp first" 'x' (lookUp True [(True,'x'),(False,'y')])
  , check "lookUp middle" "two" (lookUp (2::Int) [(1,"one"),(2,"two"),(3,"three")])
  , check "lookUp list key" False (lookUp "ab" [("a",True),("ab",False)])
  , check "simplify Null" Null (simplify Null)
  , check "simplify re3 unchanged" re3 (simplify re3)
  , check "simplify a?" opt (simplify (Opt a))
  , check "simplify a+" (Seq a (Rep a)) (simplify (Plus a))
  , check "simplify re5" "(ab|)dd*" (showRE (simplify re5))
  , check "simplify nested (a?)+" (Seq opt (Rep opt)) (simplify (Plus (Opt a)))
  , check "simplify under Rep and Alt"
      (Rep (Alt (Seq a (Rep a)) opt)) (simplify (Rep (Alt (Plus a) (Opt a))))
  ]
  where
    a = Term 'a'
    opt = Alt a Null

-- Table 1, Figure 1 and additional boundary cases.
examples :: [(String, RE, Automaton, Automaton, [String], [String])]
examples =
  [ ("Figure", reFigure, ndaFigure, daFigure,
      ["c","ac","bc","aac","ababc"], ["","cc","ad","ab","ca"])
  , ("1", re1, nda1, da1, ["x1","x2","y1","y2"], ["","x","x3","xy1","y12"])
  , ("2", re2, nda2, da2, ["x","x'","x'''"], ["","y","'","x'x"])
  , ("3", re3, nda3, da3, ["","c","ab","abababccab"], ["d","ac","cccb","a"])
  , ("4", re4, nda4, da4, ["a","aa"], ["","b","aaa"])
  , ("5", re5, nda5, da5, ["d","dd","abd","abddd"], ["","ab","bd","ababd","ad"])
  ]

part2 :: [Test]
part2 =
  [ check "startState nda1" 1 (startState nda1)
  , check "startState da" 0 (startState da)
  , unordered "terminalStates nda1" [2] (terminalStates nda1)
  , unordered "terminalStates da4" [2,3] (terminalStates da4)
  , unordered "transitions nd" [(1,2,C 'a'),(1,3,C 'b'),(2,3,Eps),(2,4,C 'c')]
      (transitions nd)
  , check "transitions empty" [] (transitions (8,[8],[]))
  , check "isTerminal 2 nda1" True (isTerminal 2 nda1)
  , check "isTerminal 3 da4" True (isTerminal 3 da4)
  , check "isTerminal 5 nda2" False (isTerminal 5 nda2)
  , unordered "transitionsFrom 5 ndaFigure" [(5,7,Eps),(5,9,Eps)] (transitionsFrom 5 ndaFigure)
  , unordered "transitionsFrom 10 nda3" [(10,6,C 'b')] (transitionsFrom 10 nda3)
  , check "transitionsFrom missing state" [] (transitionsFrom 99 nda3)
  , check "transitionsFrom terminal" [] (transitionsFrom 2 nda1)
  , check "labels empty" [] (labels [])
  , check "labels Eps only" [] (labels [(1,2,Eps)])
  , unordered "labels nda3" [C 'a',C 'c',C 'b'] (labels edges3)
  , unordered "labels duplicates" [C 'x',C 'y']
      (labels [(1,2,C 'x'),(2,3,Eps),(1,4,C 'y'),(3,4,C 'x')])
  , check "accepts empty via Eps chain" True (accepts (7,[9],[(7,8,Eps),(8,9,Eps)]) "")
  , check "accepts trailing Eps" True (accepts (1,[3],[(1,2,C 'a'),(2,3,Eps)]) "a")
  , check "accepts backtrack after same label" True (accepts branch "ab")
  , check "accepts unfinished branch" False (accepts branch "a")
  , check "accepts da4 continues past terminal" True (accepts da4 "aa")
  , check "accepts da4 leftover input" False (accepts da4 "aaa")
  , check "accepts da3 terminal start" True (accepts da3 "")
  ] ++
  [ check ("accepts nda" ++ n ++ " " ++ show input) expected (accepts machine input)
  | (n,_,machine,_,yes,no) <- examples
  , (expected,inputs) <- [(True,yes),(False,no)]
  , input <- inputs ]
  where
    (_,_,edges3) = nda3
    branch = (7,[10],[(7,8,C 'a'),(7,9,C 'a'),(8,10,C 'x'),(9,10,C 'b')])

-- Figure 2 specifies the state numbers for make. For makeNDA and makeDA
-- the tests below accept other equivalent representations.
part3 :: [Test]
part3 =
  [ build "Null" Null [(4,7,Eps)] 10
  , build "Term" a [(4,7,C 'a')] 10
  , build "Seq" (Seq a b) [(4,10,C 'a'),(10,11,Eps),(11,7,C 'b')] 12
  , build "Alt" (Alt a b) [(4,10,Eps),(4,12,Eps),(10,11,C 'a'),
                            (12,13,C 'b'),(11,7,Eps),(13,7,Eps)] 14
  , build "Rep" (Rep a) [(4,7,Eps),(4,10,Eps),(10,11,C 'a'),(11,10,Eps),(11,7,Eps)] 12
  , check "make re1 next free state" 13 (snd (make re1 1 2 3))
  ] ++
  [ ("makeNDA " ++ name, difference expected (makeNDA expression))
  | (name,expression,expected,_) <- machines ]
  where
    a = Term 'a'
    b = Term 'b'
    build name expression edges next =
      let (actual,k) = make expression 4 7 10
      in check ("make " ++ name) (sort edges,next) (sort actual,k)

machines :: [(String, RE, Automaton, Automaton)]
machines =
  [ ("Null", Null, (1,[2],[(1,2,Eps)]), (1,[1],[]))
  , ("Term 'x'", Term 'x', (1,[2],[(1,2,C 'x')]), (1,[2],[(1,2,C 'x')]))
  ] ++ [("re" ++ n,expr,nda,dfa) | (n,expr,nda,dfa,_,_) <- examples]

part4 :: [Test]
part4 =
  [ unordered "getFrontier 1 nda3" frontier3 (getFrontier 1 nda3)
  , unordered "getFrontier 1 ndaFigure" [(4,2,C 'c'),(7,8,C 'a'),(9,10,C 'b')]
      (getFrontier 1 ndaFigure)
  , unordered "getFrontier 1 nda4" [(4,2,C 'a'),(5,6,C 'a')] (getFrontier 1 nda4)
  , check "getFrontier terminal" [(2,2,Eps)] (getFrontier 2 nda3)
  , unordered "getFrontier mixed Eps and character" [(1,3,C 'a'),(2,4,C 'a'),(2,4,C 'b')]
      (getFrontier 1 nd')
  , check "groupTransitions empty" [] (groupTransitions [])
  , check "groupTransitions phantom only" [] (groupTransitions [(2,2,Eps)])
  , groups "nda3" [(C 'a',[9]),(C 'c',[8])] frontier3
  , groups "same label" [(C 'a',[7,9])] [(3,7,C 'a'),(5,9,C 'a')]
  , groups "unique targets" [(C 'a',[4,6]),(C 'b',[4])]
      [(1,6,C 'a'),(2,4,C 'b'),(3,4,C 'a'),(5,6,C 'a'),(4,4,Eps)]
  ] ++
  [ ("makeDA " ++ name, verifyDA expected (makeDA nda))
  | (name,_,nda,expected) <- machines ]
  where
    frontier3 = [(2,2,Eps),(5,9,C 'a'),(7,8,C 'c')]
    groups name expected edges = unordered ("groupTransitions " ++ name) expected
      [(label,sort targets) | (label,targets) <- groupTransitions edges]

verifyDA :: Automaton -> Automaton -> String
verifyDA expected actual@(_,_,edges)
  | any (\(_,_,l) -> l == Eps) edges = "DA contains Eps"
  | nub keys /= keys = "multiple transitions for the same state and label"
  | otherwise = difference expected actual
  where keys = [(s,l) | (s,_,l) <- edges]

-- Compare languages independently of accepts. Visit pairs of reachable
-- state sets and report a shortest input on which the machines disagree.
difference :: Automaton -> Automaton -> String
difference (s,finals,edges) (t,otherFinals,otherEdges) =
    visit [] [(closure edges [s], closure otherEdges [t], "")]
  where
    alphabet = nub [c | (_,_,C c) <- edges ++ otherEdges]
    closure ts xs =
      let ys = sort (nub (xs ++ [v | (u,v,Eps) <- ts, elem u xs]))
      in if xs == ys then xs else closure ts ys
    step ts xs c = closure ts [v | (u,v,C d) <- ts, elem u xs, c == d]
    visit _ [] = ""
    visit seen ((xs,ys,input):rest)
      | elem (xs,ys) seen = visit seen rest
      | expected /= actual = "on " ++ show input ++ " expected " ++ show expected
                            ++ ", got " ++ show actual
      | otherwise = visit ((xs,ys):seen) (rest ++
          [(step edges xs c,step otherEdges ys c,input ++ [c]) | c <- alphabet])
      where
        expected = any (flip elem finals) xs
        actual = any (flip elem otherFinals) ys

runTest :: Test -> IO Bool
runTest (name,message) = do
  let detail = take 400 message
  result <- try (timeout 2000000 (evaluate (length detail)))
  case result :: Either SomeException (Maybe Int) of
    Left err -> failure (takeWhile (/= '\n') (displayException err))
    Right Nothing -> failure "timeout (2s)"
    Right (Just 0) -> return True
    Right _ -> failure detail
  where
    failure reason = putStrLn ("  FAIL " ++ name ++ " -- " ++ reason) >> return False

main :: IO ()
main = do
  args <- getArgs
  let selected part name = null args || elem part args || elem (takeWhile (/= ' ') name) args
      sections = zip ["1","2","3","4"] [part1,part2,part3,part4]
  results <- forM sections $ \(part,tests) -> do
    let chosen = filter (selected part . fst) tests
    outcomes <- mapM runTest chosen
    unless (null chosen) $ putStrLn ("Part " ++ part ++ ": " ++
      show (length (filter id outcomes)) ++ "/" ++ show (length chosen) ++ " passed")
    return outcomes
  when (null (concat results)) (die "No matching tests. Use 1, 2, 3, 4 or a function name.")
  unless (and (concat results)) exitFailure

