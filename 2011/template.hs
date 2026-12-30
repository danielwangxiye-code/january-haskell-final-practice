import Data.Maybe
import Data.Char (intToDigit)


data Expr = Number Int |
            Boolean Bool |
            Id String  |
            Prim String |
            Cond Expr Expr Expr |
            App Expr Expr |
            Fun String Expr
          deriving (Eq, Show)

data Type = TInt |
            TBool |
            TFun Type Type |
            TVar String |
            TErr 
          deriving (Eq, Show)

showT :: Type -> String
showT TInt  
  = "Int"
showT TBool 
  = "Bool"
showT (TFun t t') 
  = "(" ++ showT t ++ " -> " ++ showT t' ++ ")"
showT (TVar a) 
  = a
showT TErr  
  = "Type error"

type TypeTable = [(String, Type)]

type TEnv 
  = TypeTable    -- i.e. [(String, Type)]

type Sub 
  = TypeTable    -- i.e. [(String, Type)]  

-- Built-in function types...
primTypes :: TypeTable
primTypes 
  = [("+", TFun TInt (TFun TInt TInt)),
     (">", TFun TInt (TFun TInt TBool)),
     ("==", TFun TInt (TFun TInt TBool)),
     ("not", TFun TBool TBool)]

------------------------------------------------------
-- PART I

-- Pre: The search item is in the table
lookUp :: Eq a => a -> [(a, b)] -> b
lookUp key
  = tryToLookUp key undefined

tryToLookUp :: Eq a => a -> b -> [(a, b)] -> b
tryToLookUp key defaultVal itemList
  | length mapping == 0 = defaultVal
  | otherwise = head mapping
    where
      mapping = [val | (k, val) <- itemList, k == key]

-- Pre: The given value is in the table
reverseLookUp :: Eq b => b -> [(a, b)] -> [a]
reverseLookUp val itemList
  = [k | (k, v) <- itemList, v == val]

occurs :: String -> Type -> Bool
occurs str givenT
  = occurs' givenT
    where
      occurs' (TFun l r) = occurs' l || occurs' r
      occurs' (TVar val) = val == str
      occurs' _ = False

------------------------------------------------------
-- PART II

-- Pre: There are no user-defined functions (constructor Fun)
-- Pre: All variables in the expression have a binding in the given 
--      type environment
inferType :: Expr -> TEnv -> Type
inferType expression binding
  = inferType' expression
    where
      inferType' (Number _) = TInt
      inferType' (Boolean _) = TBool
      inferType' (Id str) = lookUp str binding
      inferType' (Prim str) = lookUp str primTypes
      inferType' (Cond e1 e2 e3)
        | inferType' e1 == TBool && t2 == inferType' e3 = t2
        | otherwise = TErr
          where t2 = inferType' e2
      inferType' (App e1 e2)
        | parse (inferType' e1) && type1 == inferType' e2 = type2
        | otherwise = TErr
          where
            parse (TFun t1 t2) = True
            parse _ = False
            TFun type1 type2 = inferType' e1
            

------------------------------------------------------
-- PART III
applySub :: Sub -> Type -> Type
applySub binding givenT
  = applySub' givenT
    where
      applySub' (TFun t1 t2) = TFun (applySub' t1) (applySub' t2)
      applySub' (TVar str) = tryToLookUp str (TVar str) binding
      applySub' t = t

unify :: Type -> Type -> Maybe Sub
unify t t'
  = unifyPairs [(t, t')] []

unifyPairs :: [(Type, Type)] -> Sub -> Maybe Sub
unifyPairs [] binding = Just binding
unifyPairs ((t1, t2):pairs) binding
  | t1' == TInt && t2' == TInt || t1' == TBool && t2' == TBool = unifyPairs pairs binding
  | TVar s1 <- t1', TVar s2 <- t2', s1 == s2 = unifyPairs pairs binding
  | TVar s1 <- t1', occurs s1 t2' == False = unifyPairs pairs ((s1, t2'):binding)
  | TVar s2 <- t2', occurs s2 t1' == False = unifyPairs pairs ((s2, t1'):binding)
  | TFun type1 type2 <- t1', TFun type1' type2' <- t2' = unifyPairs ((type1, type2):(type1', type2'):pairs) binding
  | otherwise = Nothing
      where 
        t1' = applySub binding t1
        t2' = applySub binding t2


------------------------------------------------------
-- PART IV

updateTEnv :: TEnv -> Sub -> TEnv
updateTEnv tenv tsub
  = map modify tenv
  where
    modify (v, t) = (v, applySub tsub t)

combine :: Sub -> Sub -> Sub
combine sNew sOld
  = sNew ++ updateTEnv sOld sNew

-- In combineSubs [s1, s2,..., sn], s1 should be the *most recent* substitution
-- and will be applied *last*
combineSubs :: [Sub] -> Sub
combineSubs 
  = foldr1 combine

inferPolyType :: Expr -> Type
inferPolyType expr
  = ty
    where
      strList = zipWith (\l r -> l ++ show r) (repeat "a") [1..]
      (_, ty, _) = (inferPolyType' expr [] strList)

-- You may optionally wish to use one of the following helper function declarations
-- as suggested in the specification. 

inferPolyType' :: Expr -> TEnv -> [String] -> (Sub, Type, [String])
inferPolyType' (Number _) mapping strList = (mapping, TInt, strList)
inferPolyType' (Boolean _) mapping strList = (mapping, TBool, strList)
inferPolyType' (Id str) mapping strList = (mapping, lookUp str mapping, strList)
inferPolyType' (Prim str) mapping strList = (mapping, lookUp str primTypes, strList)
inferPolyType' (Fun str expr) mapping (s:strList)
  | TErr <- t = (mapping, TErr, strList)
  | otherwise = (mapping, TFun (applySub sub (TVar s)) t, strList)
    where 
      (sub, t, n) = inferPolyType' expr ((str, TVar s):mapping) strList


-- inferPolyType' :: Expr -> TEnv -> Int -> (Sub, Type, Int)
-- inferPolyType' (Number _) mapping strList = (mapping, TInt, strList)
-- inferPolyType' (Boolean _) mapping strList = (mapping, TBool, strList)
-- inferPolyType' (Prim str) mapping strList = (mapping, lookUp str primTypes, strList)
-- inferPolyType' (Fun str expr) mapping num 
--   where (binding, t, n) = inferPolyType' expr mapping num

------------------------------------------------------
-- Monomorphic type inference test cases from Table 1...

env :: TEnv
env = [("x",TInt),("y",TInt),("b",TBool),("c",TBool)]

ex1, ex2, ex3, ex4, ex5, ex6, ex7, ex8 :: Expr
type1, type2, type3, type4, type5, type6, type7, type8 :: Type

ex1 = Number 9
type1 = TInt

ex2 = Boolean False
type2 = TBool

ex3 = Prim "not"
type3 =  TFun TBool TBool

ex4 = App (Prim "not") (Boolean True)
type4 = TBool

ex5 = App (Prim ">") (Number 0)
type5 = TFun TInt TBool

ex6 = App (App (Prim "+") (Boolean True)) (Number 5)
type6 = TErr

ex7 = Cond (Boolean True) (Boolean False) (Id "c")
type7 = TBool

ex8 = Cond (App (Prim "==") (Number 4)) (Id "b") (Id "c")
type8 = TErr

------------------------------------------------------
-- Unification test cases from Table 2...

u1a, u1b, u2a, u2b, u3a, u3b, u4a, u4b, u5a, u5b, u6a, u6b :: Type
sub1, sub2, sub3, sub4, sub5, sub6 :: Maybe Sub

u1a = TFun (TVar "a") TInt
u1b = TVar "b"
sub1 = Just [("b",TFun (TVar "a") TInt)]

u2a = TFun TBool TBool
u2b = TFun TBool TBool
sub2 = Just []

u3a = TFun (TVar "a") TInt
u3b = TFun TBool TInt
sub3 = Just [("a",TBool)]

u4a = TBool
u4b = TFun TInt TBool
sub4 = Nothing

u5a = TFun (TVar "a") TInt
u5b = TFun TBool (TVar "b")
sub5 = Just [("b",TInt),("a",TBool)]

u6a = TFun (TVar "a") (TVar "a")
u6b = TVar "a"
sub6 = Nothing

------------------------------------------------------
-- Polymorphic type inference test cases from Table 3...

ex9, ex10, ex11, ex12, ex13, ex14 :: Expr
type9, type10, type11, type12, type13, type14 :: Type

ex9 = Fun "x" (Boolean True)
type9 = TFun (TVar "a1") TBool

ex10 = Fun "x" (Id "x")
type10 = TFun (TVar "a1") (TVar "a1")

ex11 = Fun "x" (App (Prim "not") (Id "x"))
type11 = TFun TBool TBool

ex12 = Fun "x" (Fun "y" (App (Id "y") (Id "x")))
type12 = TFun (TVar "a1") (TFun (TFun (TVar "a1") (TVar "a3")) (TVar "a3"))

ex13 = Fun "x" (Fun "y" (App (App (Id "y") (Id "x")) (Number 7)))
type13 = TFun (TVar "a1") (TFun (TFun (TVar "a1") (TFun TInt (TVar "a3"))) 
              (TVar "a3"))

ex14 = Fun "x" (Fun "y" (App (Id "x") (Prim "+"))) 
type14 = TFun (TFun (TFun TInt (TFun TInt TInt)) (TVar "a3")) 
              (TFun (TVar "a2") (TVar "a3"))

