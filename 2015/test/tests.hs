{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Data.List (nub, nubBy, sort, sortBy)
import Data.Maybe (fromMaybe)
import Memoise
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

----------------------------------------------------------------------
-- 辅助校验与独立参考实现 (Helpers & Oracles)
----------------------------------------------------------------------

-- | 检查数组表示中是否存在重复索引
hasUniqueIndices :: [(Int, Int)] -> Bool
hasUniqueIndices xs = length xs == length (nub (map fst xs))

-- | 归一化 Value（对数组按索引排序，消除合法的无序差异）
normalizeValue :: Value -> Value
normalizeValue (I n)  = I n
normalizeValue (A xs) = A (sort xs)

-- | 校验 Value 等价且数组无重复索引
shouldMatchValue :: Value -> Value -> Expectation
shouldMatchValue actual expected = do
  case actual of
    A xs -> xs `shouldSatisfy` hasUniqueIndices
    I _  -> pure ()
  normalizeValue actual `shouldBe` normalizeValue expected

-- | 独立数组语义查询（未定义索引默认为 0）
oracleIndex :: [(Int, Int)] -> Int -> Int
oracleIndex xs idx = fromMaybe 0 (lookup idx xs)

-- | 校验 State 中无重复变量名、所有数组无重复索引，且变量集合一致（忽略顺序）
hasUniqueKeys :: State -> Bool
hasUniqueKeys st = length st == length (nub (map fst st))

allArraysValid :: State -> Bool
allArraysValid = all (\(_, (_, val)) -> case val of A xs -> hasUniqueIndices xs; I _ -> True)

normalizeState :: State -> State
normalizeState =
  sortBy (\p q -> compare (fst p) (fst q))
    . map (\(k, (sc, val)) -> (k, (sc, normalizeValue val)))

shouldMatchState :: State -> State -> Expectation
shouldMatchState actual expected = do
  actual `shouldSatisfy` hasUniqueKeys
  actual `shouldSatisfy` allArraysValid
  normalizeState actual `shouldBe` normalizeState expected

-- | O(n) 线性 Fibonacci 参考实现（fib(1)=1, fib(2)=1, ...）
oracleFib :: Int -> Int
oracleFib n = fibs !! (n - 1)
  where
    fibs = 1 : 1 : zipWith (+) fibs (tail fibs)

-- | 阶乘参考实现
oracleFac :: Int -> Int
oracleFac n = product [1 .. n]

-- | 检查表达式或语句块中是否仍残留被映射函数名
expHasMapped :: [Id] -> Exp -> Bool
expHasMapped _  (Const _)      = False
expHasMapped _  (Var _)        = False
expHasMapped ms (OpApp _ l r)  = expHasMapped ms l || expHasMapped ms r
expHasMapped ms (Cond c t f)   = expHasMapped ms c || expHasMapped ms t || expHasMapped ms f
expHasMapped ms (FunApp fn es) = (fn `elem` ms) || any (expHasMapped ms) es

stmtHasMapped :: [Id] -> Statement -> Bool
stmtHasMapped ms (Assign _ ex)    = expHasMapped ms ex
stmtHasMapped ms (AssignA _ i ex) = expHasMapped ms i || expHasMapped ms ex
stmtHasMapped ms (If c b1 b2)     = expHasMapped ms c || blockHasMapped ms b1 || blockHasMapped ms b2
stmtHasMapped ms (While c b)      = expHasMapped ms c || blockHasMapped ms b
stmtHasMapped ms (Call _ _ es)    = any (expHasMapped ms) es
stmtHasMapped ms (Return ex)      = expHasMapped ms ex

blockHasMapped :: [Id] -> Block -> Bool
blockHasMapped ms = any (stmtHasMapped ms)

-- | 验证 translate' 返回的剩余新鲜标识符是 ["$1", "$2", ...] 的合法后缀
isFreshIdSuffix :: [Id] -> Bool
isFreshIdSuffix (('$' : ds) : rest) =
  case reads ds :: [(Int, String)] of
    [(k, "")] | k >= 1 ->
      take 5 (('$' : ds) : rest) == ['$' : show n | n <- [k .. k + 4]]
    _ -> False
isFreshIdSuffix _ = False

-- | 独立纯表达式求值器（用于验证 eval 的随机算术/条件表达式）
oracleEvalPure :: [(Id, Int)] -> Exp -> Int
oracleEvalPure _   (Const (I n)) = n
oracleEvalPure env (Var v)       = fromMaybe (error ("missing " ++ v)) (lookup v env)
oracleEvalPure env (OpApp op l r) =
  let vl = oracleEvalPure env l
      vr = oracleEvalPure env r
  in case op of
       Add   -> vl + vr
       Mul   -> vl * vr
       Less  -> if vl < vr then 1 else 0
       Equal -> if vl == vr then 1 else 0
       Index -> error "oracleEvalPure: Index not expected"
oracleEvalPure env (Cond c t f) =
  if oracleEvalPure env c == 1 then oracleEvalPure env t else oracleEvalPure env f
oracleEvalPure _ _ = error "oracleEvalPure: unexpected constructor"

----------------------------------------------------------------------
-- 自定义 QuickCheck 生成器
----------------------------------------------------------------------

-- | 生成键唯一的稀疏数组
newtype UniqueArray = UniqueArray [(Int, Int)]
  deriving (Eq, Show)

instance Arbitrary UniqueArray where
  arbitrary = do
    len <- choose (0, 8)
    ks <- vectorOf len (choose (-5, 10))
    vs <- vectorOf len (choose (-20, 20))
    pure . UniqueArray $ nubBy (\p q -> fst p == fst q) (zip ks vs)
  shrink (UniqueArray xs) = map UniqueArray (shrinkList (const []) xs)

-- | 生成键唯一的状态（混合 Local / Global、Int / Array）
newtype UniqueState = UniqueState State
  deriving (Eq, Show)

genValue :: Gen Value
genValue = oneof
  [ I <$> choose (-30, 30)
  , (\(UniqueArray xs) -> A xs) <$> arbitrary
  ]

genScope :: Gen Scope
genScope = elements [Local, Global]

instance Arbitrary UniqueState where
  arbitrary = do
    names <- sublistOf ["a", "b", "c", "g", "m", "n", "x", "y", "z"]
    bindings <- mapM (\nm -> (\sc v -> (nm, (sc, v))) <$> genScope <*> genValue) names
    pure (UniqueState bindings)

-- | 生成仅含整数字面量、x/y、Add/Mul/Less/Equal、Cond 的良构纯表达式
newtype PureIntExp = PureIntExp Exp
  deriving (Eq, Show)

genPurePred :: Int -> Gen Exp
genPurePred d = do
  op <- elements [Less, Equal]
  OpApp op <$> genPureExp (d - 1) <*> genPureExp (d - 1)

genPureExp :: Int -> Gen Exp
genPureExp 0 = oneof [Const . I <$> choose (-5, 5), Var <$> elements ["x", "y"]]
genPureExp d = frequency
  [ (2, Const . I <$> choose (-5, 5))
  , (2, Var <$> elements ["x", "y"])
  , (3, OpApp <$> elements [Add, Mul] <*> genPureExp (d - 1) <*> genPureExp (d - 1))
  , (2, Cond <$> genPurePred d <*> genPureExp (d - 1) <*> genPureExp (d - 1))
  ]

instance Arbitrary PureIntExp where
  arbitrary = PureIntExp <$> (choose (0, 3) >>= genPureExp)

-- | 生成用于测试 translate' 的良构表达式（混合映射函数、未映射函数、Cond、OpApp）
newtype TransExp = TransExp Exp
  deriving (Eq, Show)

genTransPred :: Int -> Gen Exp
genTransPred d = frequency
  [ (2, OpApp <$> elements [Less, Equal] <*> genTransExp (d - 1) <*> genTransExp (d - 1))
  , (2, (\arg -> FunApp "p" [arg]) <$> genTransExp (d - 1))
  ]

genTransExp :: Int -> Gen Exp
genTransExp 0 = oneof [Const . I <$> choose (-5, 5), Var <$> elements ["x", "y"]]
genTransExp d = frequency
  [ (2, Const . I <$> choose (-5, 5))
  , (2, Var <$> elements ["x", "y"])
  , (3, OpApp <$> elements [Add, Mul] <*> genTransExp (d - 1) <*> genTransExp (d - 1))
  , (3, Cond <$> genTransPred d <*> genTransExp (d - 1) <*> genTransExp (d - 1))
  , (3, (\fn arg -> FunApp fn [arg]) <$> elements ["g", "h"] <*> genTransExp (d - 1))
  , (2, (\a b -> FunApp "biggest" [a, b]) <$> genTransExp (d - 1) <*> genTransExp (d - 1))
  ]

instance Arbitrary TransExp where
  arbitrary = TransExp <$> (choose (0, 3) >>= genTransExp)

----------------------------------------------------------------------
-- Part IV 测试用辅助纯函数与对应过程
----------------------------------------------------------------------

-- p(n) = if n < 10 then 1 else 0
pFun :: FunDef
pFun = ("p", (["n"], OpApp Less (Var "n") (intToExp 10)))

-- g(n) = n * 3
gFun :: FunDef
gFun = ("g", (["n"], OpApp Mul (Var "n") (intToExp 3)))

-- h(n) = n * 2 + (-5)
hFun :: FunDef
hFun = ("h", (["n"], OpApp Add (OpApp Mul (Var "n") (intToExp 2)) (intToExp (-5))))

-- 带全局调用计数器 pCalls / gCalls 的过程版本，用于验证 Cond 短路不被多余求值
pProcCounted :: ProcDef
pProcCounted =
  ("pProc",
   (["n"],
    [ Assign "pCalls" (OpApp Add (Var "pCalls") (intToExp 1))
    , Return (OpApp Less (Var "n") (intToExp 10))
    ]))

gProcCounted :: ProcDef
gProcCounted =
  ("gProc",
   (["n"],
    [ Assign "gCalls" (OpApp Add (Var "gCalls") (intToExp 1))
    , Return (OpApp Mul (Var "n") (intToExp 3))
    ]))

hProcPlain :: ProcDef
hProcPlain =
  ("hProc",
   (["n"], [Return (OpApp Add (OpApp Mul (Var "n") (intToExp 2)) (intToExp (-5)))]))

pProcPlain :: ProcDef
pProcPlain = ("pProc", (["n"], [Return (OpApp Less (Var "n") (intToExp 10))]))

gProcPlain :: ProcDef
gProcPlain = ("gProc", (["n"], [Return (OpApp Mul (Var "n") (intToExp 3))]))

----------------------------------------------------------------------
-- 主测试入口
----------------------------------------------------------------------

main :: IO ()
main = hspec $ do
  part1Spec
  part2Spec
  part3Spec
  part4Spec

----------------------------------------------------------------------
-- PART I: Basic utilities
----------------------------------------------------------------------

part1Spec :: Spec
part1Spec = describe "Part I - Basic utilities" $ do

  describe "getValue" $ do
    it "passes specification examples and ignores scope" $ do
      getValue "x" sampleState `shouldBe` I 5
      getValue "y" sampleState `shouldBe` I 2
      getValue "a" sampleState `shouldMatchValue` listToVal [4, 2, 7]

    it "returns the leftmost (most recent) binding when shadowed" $ do
      let shadowed1 = [("x", (Local, I 10)), ("x", (Global, I 99))]
          shadowed2 = [("x", (Global, I 77)), ("x", (Local, I 10))]
      getValue "x" shadowed1 `shouldBe` I 10
      getValue "x" shadowed2 `shouldBe` I 77

    prop "returns the leftmost binding value on random states" $
      \(UniqueState st) (k :: Int) ->
        let nm = "v" ++ show (abs k `mod` 5)
            st' = (nm, (Local, I k)) : st
        in getValue nm st' == I k

  describe "getLocals and getGlobals" $ do
    it "passes specification examples and preserves original order" $ do
      getLocals sampleState `shouldBe` [("x", (Local, I 5))]
      getGlobals sampleState `shouldBe`
        [("y", (Global, I 2)), ("a", (Global, A [(0, 4), (1, 2), (2, 7)]))]

    it "handles empty, homogeneous, interleaved, and shadowed states" $ do
      getLocals [] `shouldBe` []
      getGlobals [] `shouldBe` []
      let mixed =
            [ ("g1", (Global, I 1))
            , ("l1", (Local, I 2))
            , ("x",  (Local, I 3))
            , ("g2", (Global, A []))
            , ("x",  (Global, I 4))
            , ("l2", (Local, I 5))
            ]
      getLocals mixed `shouldBe`
        [("l1", (Local, I 2)), ("x", (Local, I 3)), ("l2", (Local, I 5))]
      getGlobals mixed `shouldBe`
        [("g1", (Global, I 1)), ("g2", (Global, A [])), ("x", (Global, I 4))]

    prop "partitions any state cleanly while preserving order" $
      \(UniqueState st) ->
        let ls = getLocals st
            gs = getGlobals st
            allLocal  = all (\(_, (sc, _)) -> sc == Local) ls
            allGlobal = all (\(_, (sc, _)) -> sc == Global) gs
        in allLocal && allGlobal && length ls + length gs == length st

  describe "assignArray" $ do
    it "passes specification example without duplicate indices" $ do
      assignArray (getValue "a" sampleState) (I 2) (I 1)
        `shouldMatchValue` A [(0, 4), (1, 2), (2, 1)]

    it "inserts into empty arrays, sparse indices, negative indices, and overwrites repeatedly" $ do
      assignArray (A []) (I 3) (I 42) `shouldMatchValue` A [(3, 42)]
      assignArray (A [(0, 10)]) (I (-2)) (I 99) `shouldMatchValue` A [(-2, 99), (0, 10)]
      let step1 = assignArray (A [(0, 1), (5, 2)]) (I 5) (I 20)
          step2 = assignArray step1 (I 5) (I 30)
          step3 = assignArray step2 (I 9) (I 7)
      step3 `shouldMatchValue` A [(0, 1), (5, 30), (9, 7)]

    it "handles assigning 0 to an existing index cleanly (no duplicate keys)" $ do
      let res = assignArray (A [(0, 5), (1, 8)]) (I 0) (I 0)
      case res of
        A xs -> do
          xs `shouldSatisfy` hasUniqueIndices
          oracleIndex xs 0 `shouldBe` 0
          oracleIndex xs 1 `shouldBe` 8
        I _  -> expectationFailure "expected array Value"

    prop "maintains uniqueness and point-update semantics on random arrays" $
      \(UniqueArray xs) (idx :: Int) (val :: Int) (probe :: Int) ->
        case assignArray (A xs) (I idx) (I val) of
          A ys ->
            let expectedAt k = if k == idx then val else oracleIndex xs k
            in hasUniqueIndices ys
                 && oracleIndex ys idx == val
                 && oracleIndex ys probe == expectedAt probe
                 && all (\(k, _) -> oracleIndex ys k == expectedAt k) xs
          I _ -> False

  describe "updateVar" $ do
    it "passes specification examples" $ do
      updateVar ("x", I 6) sampleState `shouldMatchState`
        [("x", (Local, I 6)), ("y", (Global, I 2)), ("a", (Global, listToVal [4, 2, 7]))]
      updateVar ("z", I 3) [("g", (Global, I 8))] `shouldMatchState`
        [("g", (Global, I 8)), ("z", (Local, I 3))]

    it "preserves Global scope when updating globals and adds Local in empty state" $ do
      updateVar ("y", I 99) sampleState `shouldMatchState`
        [("x", (Local, I 5)), ("y", (Global, I 99)), ("a", (Global, listToVal [4, 2, 7]))]
      updateVar ("a", A [(1, 7)]) sampleState `shouldMatchState`
        [("x", (Local, I 5)), ("y", (Global, I 2)), ("a", (Global, A [(1, 7)]))]
      updateVar ("k", I 1) [] `shouldMatchState` [("k", (Local, I 1))]

    it "updates only the leftmost shadowed binding and preserves shadowed global" $ do
      let st = [("x", (Local, I 1)), ("y", (Global, I 2)), ("x", (Global, I 100))]
          st' = updateVar ("x", I 42) st
      -- 更新后最左侧应为 (Local, I 42)
      lookup "x" st' `shouldBe` Just (Local, I 42)
      getValue "x" st' `shouldBe` I 42
      -- 被遮蔽的全局变量 x=100 不能被误改或删除
      getValue "x" (getGlobals st') `shouldBe` I 100
      getValue "y" st' `shouldBe` I 2

    prop "preserves existing scope or introduces Local on unique-key states" $
      \(UniqueState st) (v :: Int) ->
        forAll (elements ["a", "x", "y", "freshVar"]) $ \nm ->
          let st' = updateVar (nm, I v) st
              expectedScope = maybe Local fst (lookup nm st)
          in hasUniqueKeys st'
               && lookup nm st' == Just (expectedScope, I v)
               && all (\(k, b) -> k == nm || lookup k st' == Just b) st

----------------------------------------------------------------------
-- PART II: Expression evaluation
----------------------------------------------------------------------

part2Spec :: Spec
part2Spec = describe "Part II - Expression evaluation" $ do

  describe "applyOp" $ do
    it "passes all specification examples" $ do
      applyOp Add (I 6) (I (-2)) `shouldBe` I 4
      applyOp Mul (I 3) (I 4) `shouldBe` I 12
      applyOp Less (I 7) (I 0) `shouldBe` I 0
      applyOp Equal (I 2) (I 2) `shouldBe` I 1
      applyOp Index (A [(1, 1), (0, 3)]) (I 0) `shouldBe` I 3
      applyOp Index (A [(1, 1), (0, 3)]) (I 2) `shouldBe` I 0

    it "handles boundary comparisons and sparse/empty array indexing" $ do
      applyOp Less (I 5) (I 5) `shouldBe` I 0
      applyOp Less (I (-5)) (I (-2)) `shouldBe` I 1
      applyOp Equal (I (-3)) (I (-3)) `shouldBe` I 1
      applyOp Equal (I 0) (I 1) `shouldBe` I 0
      applyOp Index (A []) (I 0) `shouldBe` I 0
      applyOp Index (A [(3, 1), (0, 3), (5, 12)]) (I 5) `shouldBe` I 12
      applyOp Index (A [(3, 1), (0, 3), (5, 12)]) (I 4) `shouldBe` I 0
      applyOp Index (A [(-1, 9)]) (I (-1)) `shouldBe` I 9

    prop "matches Haskell arithmetic/comparison/lookup semantics" $
      \(m :: Int) (n :: Int) (UniqueArray xs) ->
        applyOp Add (I m) (I n) == I (m + n)
          && applyOp Mul (I m) (I n) == I (m * n)
          && applyOp Less (I m) (I n) == I (if m < n then 1 else 0)
          && applyOp Equal (I m) (I n) == I (if m == n then 1 else 0)
          && applyOp Index (A xs) (I m) == I (oracleIndex xs m)

  describe "bindArgs" $ do
    it "passes specification example and empty/multi-arg cases" $ do
      bindArgs ["x", "a"] [I 6, A [(1, 1), (0, 3)]] `shouldBe`
        [("x", (Local, I 6)), ("a", (Local, A [(1, 1), (0, 3)]))]
      bindArgs [] [] `shouldBe` []
      bindArgs ["p"] [I 0] `shouldBe` [("p", (Local, I 0))]

    prop "binds every argument as Local in exact order" $
      \(xs :: [Int]) ->
        let nms = ["arg" ++ show i | i <- [0 .. length xs - 1]]
            vals = map I xs
        in bindArgs nms vals == zip nms (map (\v -> (Local, v)) vals)

  describe "evalArgs" $ do
    it "evaluates empty and mixed expression lists in order" $ do
      evalArgs [] [fib] sampleState `shouldBe` []
      evalArgs [e1, e2, e3, e4, e5] [fib] sampleState
        `shouldBe` [I 1, I 2, I 7, I 5, I 8]

  describe "eval" $ do
    it "passes all specification examples e1..e5" $ do
      eval e1 [] sampleState `shouldBe` I 1
      eval e2 [] sampleState `shouldBe` I 2
      eval e3 [] sampleState `shouldBe` I 7
      eval e4 [] sampleState `shouldBe` I 5
      eval e5 [fib] sampleState `shouldBe` I 8

    it "evaluates array constants and array indexing expressions" $ do
      eval sampleArray [] [] `shouldMatchValue` listToVal [9, 5, 7, 1]
      eval (OpApp Index (Var "a") (intToExp 2)) [] sampleState `shouldBe` I 7
      eval (OpApp Index (Var "a") (intToExp 99)) [] sampleState `shouldBe` I 0

    it "short-circuits Cond (does not evaluate the untaken branch)" $ do
      let undefBranch = Var "doesNotExist"
      eval (Cond (intToExp 1) (intToExp 42) undefBranch) [] [] `shouldBe` I 42
      eval (Cond (intToExp 0) undefBranch (intToExp 99)) [] [] `shouldBe` I 99

    it "evaluates predefined pure functions biggest, fac, sumA, and fib" $ do
      eval (FunApp "biggest" [intToExp 3, intToExp 9]) [biggest] [] `shouldBe` I 9
      eval (FunApp "biggest" [intToExp 9, intToExp 3]) [biggest] [] `shouldBe` I 9
      eval (FunApp "biggest" [intToExp (-4), intToExp (-4)]) [biggest] [] `shouldBe` I (-4)
      eval (FunApp "fac" [intToExp 0]) [fac] [] `shouldBe` I 1
      eval (FunApp "fac" [intToExp 6]) [fac] [] `shouldBe` I 720
      eval (FunApp "sumA" [sampleArray, intToExp (-1)]) [sumA] [] `shouldBe` I 0
      eval (FunApp "sumA" [sampleArray, intToExp 3]) [sumA] [] `shouldBe` I 22
      eval (FunApp "sumA" [sampleArray, intToExp 10]) [sumA] [] `shouldBe` I 22
      map (\n -> eval (FunApp "fib" [intToExp n]) [fib] []) [1 .. 10]
        `shouldBe` map (I . oracleFib) [1 .. 10]

    it "shadows outer variables with function arguments and supports zero-arg / mutual recursion" $ do
      -- 外层已有同名局部变量 x=5、全局变量 y=2，调用 addXY(100, 200) 必须以参数为准
      let addXY = ("addXY", (["x", "y"], OpApp Add (Var "x") (Var "y")))
          const42 = ("const42", ([], intToExp 42))
          isEven =
            ("isEven",
             (["n"], Cond (OpApp Equal (Var "n") (intToExp 0))
                          (intToExp 1)
                          (FunApp "isOdd" [OpApp Add (Var "n") (intToExp (-1))])))
          isOdd =
            ("isOdd",
             (["n"], Cond (OpApp Equal (Var "n") (intToExp 0))
                          (intToExp 0)
                          (FunApp "isEven" [OpApp Add (Var "n") (intToExp (-1))])))
      eval (FunApp "addXY" [intToExp 100, intToExp 200]) [addXY] sampleState `shouldBe` I 300
      eval (FunApp "const42" []) [const42] [] `shouldBe` I 42
      eval (FunApp "isEven" [intToExp 8]) [isEven, isOdd] [] `shouldBe` I 1
      eval (FunApp "isEven" [intToExp 7]) [isEven, isOdd] [] `shouldBe` I 0
      eval (FunApp "biggest" [FunApp "fib" [intToExp 7], FunApp "fac" [intToExp 4]])
           [biggest, fib, fac] [] `shouldBe` I 24

    prop "evaluates arbitrary pure arithmetic/conditional expressions accurately" $
      \(PureIntExp ex) (xv :: Int) (yv :: Int) ->
        let st = [("x", (Local, I xv)), ("y", (Global, I yv))]
        in eval ex [] st == I (oracleEvalPure [("x", xv), ("y", yv)] ex)

    prop "sumA matches sum of prefix with 0-padding on random lists" $
      \(xs :: [Int]) (Small n) ->
        let expected = if n < 0 then 0 else sum (take (n + 1) xs)
        in eval (FunApp "sumA" [listToExp xs, intToExp n]) [sumA] [] == I expected

----------------------------------------------------------------------
-- PART III: Procedure execution
----------------------------------------------------------------------

part3Spec :: Spec
part3Spec = describe "Part III - Procedure execution" $ do

  describe "Assign and AssignA" $ do
    it "updates existing Local/Global variables and creates new Local variables" $ do
      executeStatement (Assign "x" (OpApp Add (Var "x") (intToExp 10))) [] [] sampleState
        `shouldMatchState`
        [("x", (Local, I 15)), ("y", (Global, I 2)), ("a", (Global, listToVal [4, 2, 7]))]
      executeStatement (Assign "y" (intToExp 99)) [] [] sampleState
        `shouldMatchState`
        [("x", (Local, I 5)), ("y", (Global, I 99)), ("a", (Global, listToVal [4, 2, 7]))]
      executeStatement (Assign "z" (FunApp "biggest" [Var "x", Var "y"])) [biggest] [] sampleState
        `shouldMatchState`
        [ ("x", (Local, I 5)), ("y", (Global, I 2))
        , ("a", (Global, listToVal [4, 2, 7])), ("z", (Local, I 5)) ]

    it "updates array elements in place while preserving array scope and uniqueness" $ do
      let st1 = executeStatement (AssignA "a" (intToExp 1) (intToExp 88)) [] [] sampleState
          st2 = executeStatement (AssignA "a" (Var "x") (OpApp Index (Var "a") (intToExp 0))) [] [] st1
      st2 `shouldMatchState`
        [ ("x", (Local, I 5))
        , ("y", (Global, I 2))
        , ("a", (Global, A [(0, 4), (1, 88), (2, 7), (5, 4)]))
        ]
      -- 局部数组赋值后仍应为 Local
      let locArrSt = [("la", (Local, A []))]
      executeStatement (AssignA "la" (intToExp 3) (intToExp 7)) [] [] locArrSt
        `shouldMatchState` [("la", (Local, A [(3, 7)]))]

  describe "If and While" $ do
    it "executes only the selected If branch (supports empty blocks)" $ do
      let badStmt = [Assign "bad" (Var "missingVar")]
      executeStatement (If (intToExp 1) [Assign "r" (intToExp 10)] badStmt) [] [] []
        `shouldMatchState` [("r", (Local, I 10))]
      executeStatement (If (intToExp 0) badStmt [Assign "r" (intToExp 20)]) [] [] []
        `shouldMatchState` [("r", (Local, I 20))]
      executeStatement (If (intToExp 0) [Assign "r" (intToExp 1)] []) [] [] [("x", (Local, I 3))]
        `shouldMatchState` [("x", (Local, I 3))]

    it "handles While loops with 0 iterations, multiple iterations, and nesting" $ do
      -- 0 次迭代
      executeStatement (While (intToExp 0) [Assign "x" (Var "missing")]) [] [] [("x", (Local, I 1))]
        `shouldMatchState` [("x", (Local, I 1))]
      -- 嵌套循环计算 4 * 5 = 20
      let nestedLoop =
            [ Assign "acc" (intToExp 0)
            , Assign "i" (intToExp 0)
            , While (OpApp Less (Var "i") (intToExp 4))
                [ Assign "j" (intToExp 0)
                , While (OpApp Less (Var "j") (intToExp 5))
                    [ Assign "acc" (OpApp Add (Var "acc") (intToExp 1))
                    , Assign "j" (OpApp Add (Var "j") (intToExp 1))
                    ]
                , Assign "i" (OpApp Add (Var "i") (intToExp 1))
                ]
            ]
          res = executeBlock nestedLoop [] [] []
      getValue "acc" res `shouldBe` I 20

  describe "Return and predefined functional executors" $ do
    it "binds $res as a Local variable via Return" $ do
      execBiggest 7 12 `shouldMatchState` [("$res", (Local, I 12))]
      execFac 5 `shouldMatchState` [("$res", (Local, I 120))]
      execSumA [9, 5, 7, 1] 3 `shouldMatchState` [("$res", (Local, I 22))]
      executeBlock [] [] [] sampleState `shouldMatchState` sampleState

  describe "Call scoping rules (isolation, globals, shadowing, void calls)" $ do
    it "passes predefined procedure executors (gAdd, sumA', global sumA')" $ do
      execGAdd 13 29 `shouldMatchState` [("gSum", (Global, I 42))]
      execSumA' [9, 5, 7, 1] 3 `shouldMatchState` [("s", (Local, I 22))]
      execGlobalSumA' [9, 5, 7, 1] 3 `shouldMatchState` [("s", (Global, I 22))]

    it "does not leak callee locals ($res, params, temps) and isolates caller locals" $ do
      let callee =
            ("callee",
             (["u"],
              [ Assign "temp" (OpApp Add (Var "u") (intToExp 1))
              , Assign "callerLoc" (intToExp 999)
              , Return (Var "temp")
              ]))
          initSt = [("callerLoc", (Local, I 7)), ("g", (Global, I 1))]
          res = executeBlock [Call "ans" "callee" [Var "callerLoc"]] [] [callee] initSt
      res `shouldMatchState`
        [("callerLoc", (Local, I 7)), ("g", (Global, I 1)), ("ans", (Local, I 8))]

    it "does not modify caller state when void Call writes to a non-global variable" $ do
      let initSt = [("gSum", (Local, I 50))]
          res = executeBlock [Call "" "gAdd" [intToExp 3, intToExp 4]] [] [gAdd] initSt
      -- gSum 在调用方只是 Local，不可被被调过程作为全局变量修改
      res `shouldMatchState` [("gSum", (Local, I 50))]

    it "lets a procedure parameter shadow a Global variable without overwriting that Global" $ do
      -- Section 3.1 核心规则：参数与全局变量同名时，过程体内参数遮蔽全局变量，
      -- 且返回后原全局变量的值和作用域必须完好无损
      let shadowProc =
            ("shadowProc",
             (["g"],
              [ Assign "h" (Var "g")
              , Assign "g" (OpApp Add (Var "g") (intToExp 1))
              , Return (Var "g")
              ]))
          initSt = [("g", (Global, I 100)), ("h", (Global, I 0)), ("loc", (Local, I 5))]
          res = executeBlock [Call "out" "shadowProc" [intToExp 7]] [] [shadowProc] initSt
      res `shouldMatchState`
        [ ("g", (Global, I 100))
        , ("h", (Global, I 7))
        , ("loc", (Local, I 5))
        , ("out", (Local, I 8))
        ]

  describe "Recursive and memoised Fibonacci procedures (fibP, fibM)" $ do
    it "execFibP matches fibH for n = 1..10" $
      mapM_ (\n -> getValue "f" (execFibP n) `shouldBe` I (oracleFib n)) [1 .. 10]

    it "execFibM matches fibH for n = 1..12 and populates fibPres/fibTab" $ do
      getValue "f" (execFibM 1) `shouldBe` I 1
      getValue "f" (execFibM 2) `shouldBe` I 1
      mapM_ (\n -> do
        let st = execFibM n
        getValue "f" st `shouldBe` I (oracleFib n)
        getValue "fibPres" st `shouldMatchValue` A [(k, 1) | k <- [1 .. n - 1]]
        getValue "fibTab" st `shouldMatchValue` A [(k, oracleFib k) | k <- [1 .. n - 1]]
        ) [3 .. 12]

    it "computes execFibM 35 rapidly with exact memo tables (spec Section 5.3.2)" $ do
      let st = execFibM 35
      st `shouldMatchState`
        [ ("fibPres", (Global, A [(k, 1) | k <- [1 .. 34]]))
        , ("fibTab",  (Global, A [(k, oracleFib k) | k <- [1 .. 34]]))
        , ("f",       (Local, I 9227465))
        ]

    it "hits memo table on repeated calls without recomputing" $ do
      let countedBody =
            ("countedBody",
             (["n"],
              [ Assign "bodyCalls" (OpApp Add (Var "bodyCalls") (intToExp 1))
              , Return (OpApp Mul (Var "n") (Var "n"))
              ]))
          mgr = memoise "sqMgr" "n" "countedBody" "sqPres" "sqTab"
          initSt =
            [ ("bodyCalls", (Global, I 0))
            , ("sqPres", (Global, A []))
            , ("sqTab",  (Global, A []))
            ]
          prog =
            [ Call "r1" "sqMgr" [intToExp 6]
            , Call "r2" "sqMgr" [intToExp 6]
            , Call "r3" "sqMgr" [intToExp 6]
            ]
          res = executeBlock prog [] [countedBody, mgr] initSt
      getValue "r1" res `shouldBe` I 36
      getValue "r2" res `shouldBe` I 36
      getValue "r3" res `shouldBe` I 36
      getValue "bodyCalls" res `shouldBe` I 1

    prop "execBiggest matches max and execGAdd matches addition" $
      \(m :: Int) (n :: Int) ->
        getValue "$res" (execBiggest m n) == I (max m n)
          && getValue "gSum" (execGAdd m n) == I (m + n)

    prop "execSumA' agrees with functional execSumA on random arrays" $
      \(xs :: [Int]) (Small n) ->
        getValue "s" (execSumA' xs n) == getValue "$res" (execSumA xs n)

----------------------------------------------------------------------
-- PART IV: Memoisation (translate & translate')
----------------------------------------------------------------------

part4Spec :: Spec
part4Spec = describe "Part IV - Memoisation (translate & translate')" $ do
  let freshIds = ['$' : show n | n <- [1 :: Int ..]]

  describe "translate' structural invariants" $ do
    it "returns empty block and unchanged expression when no mapped function appears" $ do
      let nmap = [("fib", "fibManager")]
          pureCases =
            [ Const (I 42)
            , Var "x"
            , OpApp Add (Var "x") (intToExp 1)
            , Cond (OpApp Less (Var "x") (Var "y")) (Var "x") (Var "y")
            , FunApp "biggest" [Var "x", Var "y"]
            ]
      mapM_ (\ex -> do
        let (blk, ex', ids') = translate' ex nmap freshIds
        blk `shouldBe` []
        ex' `shouldBe` ex
        ids' `shouldSatisfy` isFreshIdSuffix
        ) pureCases

    it "eliminates all mapped FunApps and preserves fresh-ID suffix invariant" $ do
      let (_, (_, fibBlk)) = fibMGenerator
      blockHasMapped ["fib"] fibBlk `shouldBe` False
      let (blk1, ex1, ids1) = translate' (FunApp "fib" [Var "n"]) [("fib", "fibManager")] freshIds
      blk1 `shouldSatisfy` (not . null)
      blockHasMapped ["fib"] blk1 `shouldBe` False
      expHasMapped ["fib"] ex1 `shouldBe` False
      ids1 `shouldSatisfy` isFreshIdSuffix

  describe "translate end-to-end execution" $ do
    it "fibMGenerator + fibTableManager computes fib(1..12) and fib(35) accurately" $ do
      let runGen n = executeBlock [Call "f" "fibM" [intToExp n]] [] [fibMGenerator, fibTableManager] fibState
      mapM_ (\n -> getValue "f" (runGen n) `shouldBe` I (oracleFib n)) [1 .. 12]
      let st35 = runGen 35
      st35 `shouldMatchState`
        [ ("fibPres", (Global, A [(k, 1) | k <- [1 .. 34]]))
        , ("fibTab",  (Global, A [(k, oracleFib k) | k <- [1 .. 34]]))
        , ("f",       (Local, I 9227465))
        ]

    it "translates fac into a working memoised procedure" $ do
      let facM = translate fac "facM" [("fac", "facMgr")]
          facMgr = memoise "facMgr" "n" "facM" "facPres" "facTab"
          initSt = [("facPres", (Global, A [])), ("facTab", (Global, A []))]
          res = executeBlock [Call "r" "facM" [intToExp 8]] [] [facM, facMgr] initSt
      getValue "r" res `shouldBe` I (oracleFac 8)
      getValue "facTab" res `shouldMatchValue` A [(k, oracleFac k) | k <- [0 .. 7]]

    it "translates testFun correctly and preserves Cond branch short-circuiting" $ do
      let tfProc = translate testFun "testFunP" [("p", "pProc"), ("g", "gProc")]
          (_, (_, tfBlk)) = tfProc
          initSt = [("pCalls", (Global, I 0)), ("gCalls", (Global, I 0))]
          runTF xv yv =
            executeBlock [Call "res" "testFunP" [intToExp xv, intToExp yv]]
                         [] [tfProc, pProcCounted, gProcCounted] initSt
      blockHasMapped ["p", "g"] tfBlk `shouldBe` False
      -- x == y 且 p(y) == 1：走 then-then，不能调用 gProc
      let r1 = runTF 5 5
      getValue "res" r1 `shouldBe` I 6
      getValue "pCalls" r1 `shouldBe` I 1
      getValue "gCalls" r1 `shouldBe` I 0
      -- x == y 且 p(y) == 0：走 then-else，不能调用 gProc
      let r2 = runTF 12 12
      getValue "res" r2 `shouldBe` I 24
      getValue "pCalls" r2 `shouldBe` I 1
      getValue "gCalls" r2 `shouldBe` I 0
      -- x /= y：走 else，不能调用 pProc
      let r3 = runTF 5 7
      getValue "res" r3 `shouldBe` I 23
      getValue "pCalls" r3 `shouldBe` I 0
      getValue "gCalls" r3 `shouldBe` I 1

    it "handles nested mapped calls, unmapped FunApp with mapped args, and Cond edge cases" $ do
      let nmap = [("p", "pProc"), ("g", "gProc"), ("h", "hProc")]
          funs = [pFun, gFun, hFun, biggest]
          procs = [pProcPlain, gProcPlain, hProcPlain]
          checkExpr expr xv yv = do
            let fnDef = ("testEx", (["x", "y"], expr))
                prDef = translate fnDef "testExP" nmap
                (_, (_, prBlk)) = prDef
                expected = eval expr funs [("x", (Local, I xv)), ("y", (Local, I yv))]
                actual = getValue "r" $
                  executeBlock [Call "r" "testExP" [intToExp xv, intToExp yv]]
                               funs (prDef : procs) []
            blockHasMapped ["p", "g", "h"] prBlk `shouldBe` False
            actual `shouldBe` expected
      -- 嵌套映射调用 g(h(x))
      checkExpr (FunApp "g" [FunApp "h" [Var "x"]]) 4 2
      -- 运算两侧都含映射调用（不能复用同一临时变量导致覆盖）
      checkExpr (OpApp Add (FunApp "g" [Var "x"]) (FunApp "h" [Var "y"])) 3 5
      -- 仅左/仅右含映射调用
      checkExpr (OpApp Mul (FunApp "g" [Var "x"]) (Var "y")) 3 5
      checkExpr (OpApp Mul (Var "x") (FunApp "h" [Var "y"])) 3 5
      -- 未映射函数 biggest 的参数里含映射调用
      checkExpr (FunApp "biggest" [FunApp "g" [Var "x"], FunApp "h" [Var "y"]]) 2 8
      -- Cond 仅 predicate 含映射调用，then/else 均为纯表达式
      checkExpr (Cond (FunApp "p" [Var "x"])
                      (OpApp Add (Var "x") (intToExp 1))
                      (OpApp Add (Var "x") (intToExp 2))) 5 0
      checkExpr (Cond (FunApp "p" [Var "x"])
                      (OpApp Add (Var "x") (intToExp 1))
                      (OpApp Add (Var "x") (intToExp 2))) 15 0
      -- Cond 仅 then 或仅 else 含映射调用
      checkExpr (Cond (OpApp Less (Var "x") (intToExp 0))
                      (FunApp "g" [Var "y"])
                      (intToExp 100)) (-1) 7
      checkExpr (Cond (OpApp Less (Var "x") (intToExp 0))
                      (intToExp 100)
                      (FunApp "g" [Var "y"])) 1 7

    it "supports mutually recursive memoised functions" $ do
      let mf =
            ("mf",
             (["n"], Cond (OpApp Less (Var "n") (intToExp 2))
                          (intToExp 1)
                          (OpApp Add (FunApp "mg" [OpApp Add (Var "n") (intToExp (-1))])
                                     (FunApp "mf" [OpApp Add (Var "n") (intToExp (-2))]))))
          mg =
            ("mg",
             (["n"], Cond (OpApp Less (Var "n") (intToExp 2))
                          (intToExp 2)
                          (OpApp Add (FunApp "mf" [OpApp Add (Var "n") (intToExp (-1))])
                                     (intToExp 1))))
          nmap = [("mf", "mfMgr"), ("mg", "mgMgr")]
          mfP = translate mf "mfP" nmap
          mgP = translate mg "mgP" nmap
          mfMgr = memoise "mfMgr" "n" "mfP" "mfPres" "mfTab"
          mgMgr = memoise "mgMgr" "n" "mgP" "mgPres" "mgTab"
          initSt =
            [ ("mfPres", (Global, A [])), ("mfTab", (Global, A []))
            , ("mgPres", (Global, A [])), ("mgTab", (Global, A []))
            ]
      mapM_ (\n -> do
        let expected = eval (FunApp "mf" [intToExp n]) [mf, mg] []
            actual = getValue "r" $
              executeBlock [Call "r" "mfP" [intToExp n]] [] [mfP, mgP, mfMgr, mgMgr] initSt
        actual `shouldBe` expected
        ) [0 .. 10]

    modifyMaxSuccess (const 150) $
      prop "translated random expressions match pure eval and satisfy all invariants" $
        \(TransExp ex) (Small xv) (Small yv) ->
          let nmap = [("p", "pProc"), ("g", "gProc"), ("h", "hProc")]
              mappedKeys = map fst nmap
              (blk, ex', ids') = translate' ex nmap freshIds
              pureOk = expHasMapped mappedKeys ex || (null blk && ex' == ex)
              noResidual = not (blockHasMapped mappedKeys blk) && not (expHasMapped mappedKeys ex')
              idsOk = isFreshIdSuffix ids'
              funs = [pFun, gFun, hFun, biggest]
              procs = [pProcPlain, gProcPlain, hProcPlain]
              prDef = translate ("randF", (["x", "y"], ex)) "randP" nmap
              expected = eval ex funs [("x", (Local, I xv)), ("y", (Local, I yv))]
              actual = getValue "r" $
                executeBlock [Call "r" "randP" [intToExp xv, intToExp yv]]
                             funs (prDef : procs) []
          in pureOk && noResidual && idsOk && (actual == expected)