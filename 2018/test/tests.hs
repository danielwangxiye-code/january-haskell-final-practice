{-# LANGUAGE CPP #-}
module Main where

import qualified SSA as S
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM)
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.Timeout (timeout)

type Test = (String, Bool, String)

check :: (Eq a, Show a) => String -> a -> a -> Test
check name expected actual =
  (name, expected == actual,
   "expected: " ++ show expected ++ "\n  actual:   " ++ show actual)

property :: String -> Bool -> Test
property name ok = (name, ok, "property returned False")

stateCheck :: String -> S.State -> S.State -> Test
stateCheck name expected actual = check name (sort expected) (sort actual)

-- Independent oracles: do not use the student's apply/eval/execBlock.
rApply :: S.Op -> Int -> Int -> Int
rApply S.Add x y = x + y
rApply S.Mul x y = x * y
rApply S.Eq x y = if x == y then 1 else 0
rApply S.Gtr x y = if x > y then 1 else 0

rFold :: S.Exp -> S.Exp
rFold (S.Apply op (S.Const x) (S.Const y)) = S.Const (rApply op x y)
rFold (S.Apply S.Add (S.Const 0) v@(S.Var _)) = v
rFold (S.Apply S.Add v@(S.Var _) (S.Const 0)) = v
rFold p@(S.Phi (S.Const x) (S.Const y))
  | x == y = S.Const x
  | otherwise = p
rFold e = e

rSub :: S.Id -> Int -> S.Exp -> S.Exp
rSub name value = rFold . replace
  where
    replace (S.Var x) | x == name = S.Const value
    replace (S.Apply op a b) = S.Apply op (replace a) (replace b)
    replace (S.Phi a b) = S.Phi (replace a) (replace b)
    replace e = e

rUpdate :: (S.Id, Int) -> S.State -> S.State
rUpdate (x, v) s = (x, v) : filter ((/= x) . fst) s

rEval :: S.Exp -> S.State -> Int
rEval (S.Const n) _ = n
rEval (S.Var x) s = case lookup x s of
  Just n -> n
  Nothing -> error ("reference interpreter: unbound " ++ x)
rEval (S.Apply op a b) s = rApply op (rEval a s) (rEval b s)
rEval (S.Phi _ _) _ = error "reference interpreter: unexpected Phi"

-- A shared fuel budget bounds nested loops too.
rBlock :: Int -> S.Block -> S.State -> (Int, S.State)
rBlock fuel [] s = (fuel, s)
rBlock fuel (stmt : rest) s =
  let (fuel', s') = rStatement fuel stmt s
  in rBlock fuel' rest s'

rStatement :: Int -> S.Statement -> S.State -> (Int, S.State)
rStatement fuel stmt s
  | fuel <= 0 = error "reference interpreter: fuel exhausted"
  | otherwise = case stmt of
      S.Assign x e -> (fuel - 1, rUpdate (x, rEval e s) s)
      S.If p yes no -> rBlock (fuel - 1) (if rEval p s == 1 then yes else no) s
      S.DoWhile body p ->
        let (fuel', s') = rBlock (fuel - 1) body s
        in if rEval p s' == 1
           then rStatement fuel' stmt s'
           else (fuel', s')

rExec :: S.Function -> [Int] -> S.State
rExec (_, args, body) values = snd (rBlock 100000 body (zip args values))

result :: S.State -> Int
result s = case lookup "$return" s of
  Just n -> n
  Nothing -> error "missing $return"

bodyOf :: S.Function -> S.Block
bodyOf (_, _, b) = b

ops :: [S.Op]
ops = [S.Add, S.Mul, S.Eq, S.Gtr]

small :: [Int]
small = [-3 .. 3]

atoms :: [S.Exp]
atoms = map S.Const small ++ map S.Var ["x", "y", "z"]

-- All expressions here respect the SSA no-nested-operators precondition.
expressions :: [S.Exp]
expressions = atoms ++ [S.Apply op a b | op <- ops, a <- atoms, b <- atoms]
                    ++ [S.Phi a b | a <- atoms, b <- atoms]

hasPhi :: S.Exp -> Bool
hasPhi (S.Phi _ _) = True
hasPhi (S.Apply _ a b) = hasPhi a || hasPhi b
hasPhi _ = False

noPhi :: S.Block -> Bool
noPhi = all go
  where
    go (S.Assign _ e) = not (hasPhi e)
    go (S.If p a b) = not (hasPhi p) && noPhi a && noPhi b
    go (S.DoWhile b p) = noPhi b && not (hasPhi p)

partI :: [Test]
partI =
  [ stateCheck "I/update empty" [("x", 3)] (S.update ("x", 3) [])
  , stateCheck "I/update existing" [("x", 3), ("y", 8)] (S.update ("x", 3) S.s1)
  , stateCheck "I/update new" [("x", 7), ("y", 8), ("z", 0)] (S.update ("z", 0) S.s1)
  , check "I/eval e1" 7 (S.eval S.e1 S.s1)
  , check "I/eval e2 nested" 64 (S.eval S.e2 S.s1)
  , stateCheck "I/execBlock empty" S.s1 (S.execBlock [] S.s1)
  , stateCheck "I/assignment reads old value" [("x", 8), ("y", 8)]
      (S.execStatement (S.Assign "x" (S.Apply S.Add (S.Var "x") (S.Const 1))) S.s1)
  , stateCheck "I/If true" [("x", 1)]
      (S.execStatement (S.If (S.Const 1) [S.Assign "x" (S.Const 1)] [S.Assign "x" (S.Const 2)]) [])
  , stateCheck "I/If false" [("x", 2)]
      (S.execStatement (S.If (S.Const 0) [S.Assign "x" (S.Const 1)] [S.Assign "x" (S.Const 2)]) [])
  , stateCheck "I/If must not execute untaken branch" [("x", 7), ("y", 8)]
      (S.execStatement (S.If (S.Const 1) [S.Assign "x" (S.Const 7)] [S.Assign "y" (S.Const 99)]) S.s1)
  , stateCheck "I/DoWhile executes at least once" [("x", 1)]
      (S.execStatement (S.DoWhile [S.Assign "x" (S.Apply S.Add (S.Var "x") (S.Const 1))] (S.Const 0)) [("x", 0)])
  , stateCheck "I/DoWhile tests updated state" [("x", 0)]
      (S.execStatement (S.DoWhile [S.Assign "x" (S.Const 0)] (S.Var "x")) [("x", 1)])
  , stateCheck "I/empty DoWhile body false" S.s1
      (S.execStatement (S.DoWhile [] (S.Const 0)) S.s1)
  ]
  ++ [stateCheck ("I/update " ++ show (s, x, n)) (rUpdate (x, n) s) (S.update (x, n) s)
     | s <- [[], S.s1, [("x", -1)], [("a", 0), ("x", 2), ("z", -5)]]
     , x <- ["x", "y", "z", "$return"], n <- small]
  ++ [check ("I/apply " ++ show (op, a, b)) (rApply op a b) (S.apply op a b)
     | op <- ops, a <- small, b <- small]
  ++ [check ("I/eval " ++ show (e, s)) (rEval e s) (S.eval e s)
     | e <- filter (not . hasPhi) expressions
     , s <- [[("x", 0), ("y", 1), ("z", -1)], [("x", 7), ("y", -3), ("z", 5)]]]
  ++ [check ("I/eval nested " ++ show (op, a, b)) (rEval e S.s1) (S.eval e S.s1)
     | op <- ops, a <- small, b <- small
     , let e = S.Apply op (S.Apply S.Add (S.Var "x") (S.Const a))
                          (S.Apply S.Mul (S.Var "y") (S.Const b))]
  ++ [stateCheck ("I/execBlock sequential " ++ show (a, b)) (snd (rBlock 100 bdy [])) (S.execBlock bdy [])
     | a <- small, b <- small
     , let bdy = [S.Assign "x" (S.Const a), S.Assign "y" (S.Const b),
                  S.Assign "x" (S.Apply S.Add (S.Var "x") (S.Var "y")),
                  S.Assign "$return" (S.Apply S.Mul (S.Var "x") (S.Const 2))]]
  ++ [stateCheck ("I/countdown " ++ show n) (snd (rBlock 1000 [stmt] [("i", n)]))
        (S.execStatement stmt [("i", n)])
     | n <- [1 .. 30]
     , let stmt = S.DoWhile [S.Assign "i" (S.Apply S.Add (S.Var "i") (S.Const (-1)))]
                            (S.Apply S.Gtr (S.Var "i") (S.Const 0))]
  ++ [check ("I/fact " ++ show n) (product [1 .. n]) (result (S.execFun S.fact [n])) | n <- [0 .. 10]]
  ++ [check ("I/loop " ++ show n) (sum [i * (i + 1) | i <- [1 .. n]])
        (result (S.execFun S.loop [n])) | n <- [0 .. 30]]
  ++ [check ("I/example " ++ show n) (if n == 10 then 21 else n + 9)
        (result (S.execFun S.example [n])) | n <- [-10 .. 20]]
  ++ [check ("I/max2 " ++ show (x, y)) (max x y) (result (S.execFun S.max2 [x, y]))
     | x <- small, y <- small]
  ++ [check "I/basicBlock" 9 (result (S.execFun S.basicBlock []))]

samples :: [(String, S.Function, S.Function, S.Function)]
samples =
  [ ("basicBlock", S.basicBlockSSA, S.basicBlockSSAPropagated, S.basicBlockOptimised)
  , ("example", S.exampleSSA, S.exampleSSAPropagated, S.exampleOptimised)
  , ("loop", S.loopSSA, S.loopSSAPropagated, S.loopOptimised)
  , ("max2", S.max2SSA, S.max2SSAPropagated, S.max2Optimised)
  ]

-- Each tuple contains an input SSA block and its exact specified result.
propCases :: [(String, S.Block, S.Block)]
propCases =
  [ ("empty", [], [])
  , ("constant return retained", [S.Assign "$return" (S.Const 42)], [S.Assign "$return" (S.Const 42)])
  , ("constant removal", [S.Assign "a" (S.Const 3), S.Assign "$return" (S.Var "a")], [S.Assign "$return" (S.Const 3)])
  , ("no alias elimination", [S.Assign "a" (S.Var "x"), S.Assign "$return" (S.Var "a")],
      [S.Assign "a" (S.Var "x"), S.Assign "$return" (S.Var "a")])
  , ("initial fold without constants to seed worklist",
      [S.Assign "a" (S.Apply S.Add (S.Const 0) (S.Var "x")), S.Assign "$return" (S.Var "a")],
      [S.Assign "a" (S.Var "x"), S.Assign "$return" (S.Var "a")])
  , ("do not prune constant condition",
      [S.If (S.Const 1) [S.Assign "$return" (S.Const 7)] [S.Assign "$return" (S.Const 9)]],
      [S.If (S.Const 1) [S.Assign "$return" (S.Const 7)] [S.Assign "$return" (S.Const 9)]])
  , ("both branch constants equal",
      [S.If (S.Var "p") [S.Assign "a" (S.Const 5)] [S.Assign "b" (S.Const 5)],
       S.Assign "c" (S.Phi (S.Var "a") (S.Var "b")), S.Assign "$return" (S.Var "c")],
      [S.If (S.Var "p") [] [], S.Assign "$return" (S.Const 5)])
  , ("both branch constants different",
      [S.If (S.Var "p") [S.Assign "a" (S.Const 5)] [S.Assign "b" (S.Const 9)],
       S.Assign "c" (S.Phi (S.Var "a") (S.Var "b")), S.Assign "$return" (S.Var "c")],
      [S.If (S.Var "p") [] [], S.Assign "c" (S.Phi (S.Const 5) (S.Const 9)), S.Assign "$return" (S.Var "c")])
  , ("outer constant reaches nested branches",
      [S.Assign "a" (S.Const 2), S.If (S.Var "p")
         [S.If (S.Var "q") [S.Assign "$return" (S.Var "a")] [S.Assign "$return" (S.Var "a")]]
         [S.Assign "$return" (S.Var "a")]],
      [S.If (S.Var "p") [S.If (S.Var "q") [S.Assign "$return" (S.Const 2)] [S.Assign "$return" (S.Const 2)]]
         [S.Assign "$return" (S.Const 2)]])
  , ("constant condition substitution",
      [S.Assign "p" (S.Const 0), S.If (S.Var "p") [S.Assign "$return" (S.Const 1)] [S.Assign "$return" (S.Const 2)]],
      [S.If (S.Const 0) [S.Assign "$return" (S.Const 1)] [S.Assign "$return" (S.Const 2)]])
  , ("constant in loop predicate and body",
      [S.Assign "z" (S.Const 0), S.DoWhile [S.Assign "$return" (S.Var "z")] (S.Var "z")],
      [S.DoWhile [S.Assign "$return" (S.Const 0)] (S.Const 0)])
  , ("loop back-edge fixed point",
      [S.Assign "a" (S.Const 3), S.DoWhile
        [S.Assign "b" (S.Phi (S.Var "a") (S.Var "c")), S.Assign "c" (S.Const 3)] (S.Const 0),
       S.Assign "$return" (S.Var "b")],
      [S.DoWhile [] (S.Const 0), S.Assign "$return" (S.Const 3)])
  ]

chain :: Int -> Int -> S.Block
chain n start = S.Assign "v0" (S.Const start)
  : [S.Assign ("v" ++ show i) (S.Apply S.Add (S.Var ("v" ++ show (i - 1))) (S.Const 1)) | i <- [1 .. n]]
  ++ [S.Assign "$return" (S.Var ("v" ++ show n))]

partII :: [Test]
partII =
  [check ("II/foldConst " ++ show e) (rFold e) (S.foldConst e) | e <- expressions]
  ++ [check ("II/sub " ++ show (x, n, e)) (rSub x n e) (S.sub x n e)
     | x <- ["x", "y", "absent"], n <- [-2 .. 2], e <- expressions]
  ++ [check ("II/sample propagate " ++ name) expected (S.applyPropagate input)
     | (name, input, expected, _) <- samples]
  ++ [check ("II/propagate " ++ name) expected (S.propagateConstants input)
     | (name, input, expected) <- propCases]
  ++ [check ("II/chain " ++ show (n, start)) [S.Assign "$return" (S.Const (start + n))]
        (S.propagateConstants (chain n start))
     | n <- [0 .. 40], start <- [-3, 0, 5]]
  ++ [check ("II/constant computation " ++ show (op, a, b))
        [S.Assign "$return" (S.Const (rApply op a b))]
        (S.propagateConstants [S.Assign "a" (S.Const a), S.Assign "b" (S.Const b),
          S.Assign "c" (S.Apply op (S.Var "a") (S.Var "b")), S.Assign "$return" (S.Var "c")])
     | op <- ops, a <- small, b <- small]
  ++ [check ("II/idempotent " ++ name) p (S.propagateConstants p)
     | (name, input, _) <- propCases, let p = S.propagateConstants input]

unPhiCases :: [(String, S.Block, S.Block)]
unPhiCases =
  [ ("empty", [], [])
  , ("plain assignments unchanged", [S.Assign "x" (S.Const 1), S.Assign "$return" (S.Var "x")],
      [S.Assign "x" (S.Const 1), S.Assign "$return" (S.Var "x")])
  , ("If without phi unchanged", [S.If (S.Var "p") [] []], [S.If (S.Var "p") [] []])
  , ("empty branches one phi",
      [S.If (S.Var "p") [] [], S.Assign "x" (S.Phi (S.Const 1) (S.Const 2)), S.Assign "$return" (S.Var "x")],
      [S.If (S.Var "p") [S.Assign "x" (S.Const 1)] [S.Assign "x" (S.Const 2)], S.Assign "$return" (S.Var "x")])
  , ("multiple If phi append in order",
      [S.If (S.Var "p") [S.Assign "a" (S.Var "x")] [S.Assign "b" (S.Var "y")],
       S.Assign "m" (S.Phi (S.Var "a") (S.Var "b")), S.Assign "k" (S.Phi (S.Const 3) (S.Const 4)),
       S.Assign "$return" (S.Var "m")],
      [S.If (S.Var "p") [S.Assign "a" (S.Var "x"), S.Assign "m" (S.Var "a"), S.Assign "k" (S.Const 3)]
         [S.Assign "b" (S.Var "y"), S.Assign "m" (S.Var "b"), S.Assign "k" (S.Const 4)],
       S.Assign "$return" (S.Var "m")])
  , ("loop one phi",
      [S.DoWhile [S.Assign "i" (S.Phi (S.Var "n") (S.Var "j")),
                  S.Assign "j" (S.Apply S.Add (S.Var "i") (S.Const (-1)))]
                 (S.Apply S.Gtr (S.Var "j") (S.Const 0)), S.Assign "$return" (S.Var "j")],
      [S.Assign "i" (S.Var "n"), S.DoWhile [S.Assign "j" (S.Apply S.Add (S.Var "i") (S.Const (-1))),
                  S.Assign "i" (S.Var "j")] (S.Apply S.Gtr (S.Var "j") (S.Const 0)),
       S.Assign "$return" (S.Var "j")])
  , ("loop phi-only body",
      [S.DoWhile [S.Assign "x" (S.Phi (S.Const 7) (S.Const 8))] (S.Const 0), S.Assign "$return" (S.Var "x")],
      [S.Assign "x" (S.Const 7), S.DoWhile [S.Assign "x" (S.Const 8)] (S.Const 0), S.Assign "$return" (S.Var "x")])
  , ("nested conditional phi",
      [S.If (S.Var "p") [S.If (S.Var "q") [] [], S.Assign "x" (S.Phi (S.Const 1) (S.Const 2))]
        [S.Assign "y" (S.Const 3)], S.Assign "z" (S.Phi (S.Var "x") (S.Var "y")),
       S.Assign "$return" (S.Var "z")],
      [S.If (S.Var "p") [S.If (S.Var "q") [S.Assign "x" (S.Const 1)] [S.Assign "x" (S.Const 2)],
         S.Assign "z" (S.Var "x")] [S.Assign "y" (S.Const 3), S.Assign "z" (S.Var "y")],
       S.Assign "$return" (S.Var "z")])
  ]

semanticInputs :: [(String, S.Function, S.Function, [[Int]])]
semanticInputs =
  [ ("basicBlock", S.basicBlock, S.basicBlockSSA, [[]])
  , ("example", S.example, S.exampleSSA, [[n] | n <- [-20 .. 30]])
  , ("loop", S.loop, S.loopSSA, [[n] | n <- [0 .. 30]])
  , ("max2", S.max2, S.max2SSA, [[x, y] | x <- [-5 .. 5], y <- [-5 .. 5]])
  ]

partIII :: [Test]
partIII =
  [check ("III/unPhi " ++ name) expected (S.unPhi input) | (name, input, expected) <- unPhiCases]
  ++ [check ("III/sample unPhi " ++ name) expected (S.applyUnPhi propagated)
     | (name, _, propagated, expected) <- samples]
  ++ [check ("III/sample optimise " ++ name) expected (S.optimise input)
     | (name, input, _, expected) <- samples]
  ++ [property ("III/no phi " ++ name) (noPhi (S.unPhi input)) | (name, input, _) <- unPhiCases]
  ++ [check ("III/unPhi idempotent " ++ name) output (S.unPhi output)
     | (name, input, _) <- unPhiCases, let output = S.unPhi input]
  ++ [check ("III/unPhi semantics " ++ name ++ show values)
        (result (rExec original values)) (result (rExec (S.applyUnPhi ssa) values))
     | (name, original, ssa, inputs) <- semanticInputs, values <- inputs]
  ++ [check ("III/optimise semantics " ++ name ++ show values)
        (result (rExec original values)) (result (rExec (S.optimise ssa) values))
     | (name, original, ssa, inputs) <- semanticInputs, values <- inputs]
  ++ [check ("III/generated branch phi " ++ show (p, a, b)) (if p == 1 then a else b)
        (result (rExec ("generated", ["p"], S.unPhi block) [p]))
     | p <- [0, 1], a <- small, b <- small
     , let block = [S.If (S.Var "p") [] [], S.Assign "m" (S.Phi (S.Const a) (S.Const b)),
                    S.Assign "$return" (S.Var "m")]]
  ++ [check ("III/generated loop phi " ++ show n) 0
        (result (rExec ("countdown", ["n"], S.unPhi block) [n]))
     | n <- [1 .. 30]
     , let block = [S.DoWhile [S.Assign "i" (S.Phi (S.Var "n") (S.Var "j")),
                     S.Assign "j" (S.Apply S.Add (S.Var "i") (S.Const (-1)))]
                    (S.Apply S.Gtr (S.Var "j") (S.Const 0)), S.Assign "$return" (S.Var "j")]]

#ifdef TEST_PART_IV
assigned :: S.Block -> [S.Id]
assigned = concatMap go
  where
    go (S.Assign x _) = [x | x /= "$return"]
    go (S.If _ a b) = assigned a ++ assigned b
    go (S.DoWhile b _) = assigned b

flatExp :: S.Exp -> Bool
flatExp (S.Apply _ a b) = atom a && atom b
flatExp (S.Phi a b) = atom a && atom b
flatExp _ = True

atom :: S.Exp -> Bool
atom (S.Const _) = True
atom (S.Var _) = True
atom _ = False

flatBlock :: S.Block -> Bool
flatBlock = all go
  where
    go (S.Assign _ e) = flatExp e
    go (S.If p a b) = flatExp p && flatBlock a && flatBlock b
    go (S.DoWhile b p) = flatExp p && flatBlock b

partIV :: [Test]
partIV = concat
  [ let generated@(name', args', body) = S.makeSSA original
        (name, args, _) = original
        ids = assigned body
    in [check ("IV/name " ++ label) name name', check ("IV/args " ++ label) args args',
        property ("IV/single assignment " ++ label) (length ids == length (nub ids)),
        property ("IV/flat expressions " ++ label) (flatBlock body)]
       ++ [check ("IV/semantics " ++ label ++ show values)
             (result (rExec original values))
             (result (rExec (S.applyUnPhi generated) values)) | values <- inputs]
       ++ [check ("IV/optimised semantics " ++ label ++ show values)
             (result (rExec original values))
             (result (rExec (S.optimise generated) values)) | values <- inputs]
  | (label, original, inputs) <-
      [("basicBlock", S.basicBlock, [[]]), ("example", S.example, [[n] | n <- [-5 .. 15]]),
       ("loop", S.loop, [[n] | n <- [0 .. 15]]), ("fact", S.fact, [[n] | n <- [0 .. 8]]),
       ("max2", S.max2, [[x, y] | x <- small, y <- small])]
  ]
#else
partIV :: [Test]
partIV = []
#endif

allTests :: [Test]
allTests = partI ++ partII ++ partIII ++ partIV

data Status = Passed | Failed | Errored | TimedOut
  deriving (Eq, Show)

type Outcome = (String, Status, String)

-- Evaluate results and diagnostics inside the per-test timeout.
runOne :: Bool -> Test -> IO Outcome
runOne verbose (name, ok, details) = do
  outcome <- try (timeout 1000000 $ do
    passed <- evaluate ok
    let message = if passed then "PASS: " ++ name
                  else "FAIL: " ++ name ++ "\n  " ++ details
    _ <- evaluate (foldr (\c n -> c `seq` (n + 1)) (0 :: Int) message)
    return (passed, message)) :: IO (Either SomeException (Maybe (Bool, String)))
  let result' = case outcome of
        Left err -> (name, Errored, "ERROR: " ++ name ++ "\n  " ++ show err)
        Right Nothing -> (name, TimedOut, "TIMEOUT: " ++ name ++ " (1 second)")
        Right (Just (passed, message)) ->
          (name, if passed then Passed else Failed, message)
      (_, _, message) = result'
  if verbose then putStrLn message else return ()
  return result'

countStatus :: Status -> [Outcome] -> Int
countStatus status = length . filter (\(_, s, _) -> s == status)

summary :: [Outcome] -> String
summary outcomes = unlines $
  [ "================ TEST SUMMARY ================"
  , "Group | Total | Passed | Failed | Errors | Timeouts"
  ] ++
  [ row label group
  | label <- ["I/", "II/", "III/", "IV/"]
  , let group = filter (\(name, _, _) -> label `isPrefixOf` name) outcomes
  , not (null group)
  ] ++
  [ row "ALL" outcomes
  , if all (\(_, s, _) -> s == Passed) outcomes
    then "RESULT: ALL PASSED" else "RESULT: FAILED"
  , "Full report: test-summary.txt (current working directory)"
  , "=============================================="
  ]
  where
    row label group = label ++ " | " ++ show (length group) ++ " | " ++
      show (countStatus Passed group) ++ " | " ++
      show (countStatus Failed group) ++ " | " ++
      show (countStatus Errored group) ++ " | " ++
      show (countStatus TimedOut group)

main :: IO ()
main = do
  args <- getArgs
  let patterns = filter (`notElem` ["--quiet", "--verbose", "--list"]) args
      matches name pattern
        | pattern `elem` ["I/", "II/", "III/", "IV/"] = pattern `isPrefixOf` name
        | otherwise = pattern `isInfixOf` name
      selected = filter (\(name, _, _) -> null patterns || any (matches name) patterns) allTests
      verbose = "--verbose" `elem` args && "--quiet" `notElem` args
  if "--list" `elem` args
    then mapM_ (putStrLn . (\(name, _, _) -> name)) selected
    else do
      putStrLn ("Running " ++ show (length selected) ++ " SSA tests...")
#ifndef TEST_PART_IV
      putStrLn "Part IV disabled; enable with cabal test -fpartiv."
#endif
      if null selected then do
        putStrLn "No tests matched."
        exitFailure
      else do
        outcomes <- forM selected (runOne verbose)
        let problems = filter (\(_, status, _) -> status /= Passed) outcomes
            report = summary outcomes ++ "\nALL TEST RESULTS\n\n" ++
              concatMap (\(_, _, message) -> message ++ "\n\n") outcomes
        writeFile "test-summary.txt" report
        if null problems then return () else do
          putStrLn "\nFailed/error/timeout cases (first 20):"
          mapM_ (\(name, status, _) -> putStrLn (show status ++ ": " ++ name)) (take 20 problems)
          if length problems > 20
            then putStrLn ("... " ++ show (length problems - 20) ++ " more; see full report.")
            else return ()
        putStrLn ("\n" ++ summary outcomes)
        if null problems then return () else exitFailure
