{-# LANGUAGE CPP #-}
module Main where

import Clues (clues)
import Data.List (nub, sort, transpose)
import qualified Examples as E
import Runner
import qualified Solver as S
import Types
import WordData (synonyms)

-- Index-based expectations, independent of the student's helper functions.
cuts :: (Ord a, Show a) => [a] -> [Test]
cuts xs =
  [ unordered ("I/split2 " ++ show xs)
      [(take i xs, drop i xs) | i <- positions] (S.split2 xs)
  , unordered ("I/split3 " ++ show xs)
      [(take i xs, middle i j, drop j xs) | i <- positions, j <- positions, i <= j]
      (S.split3 xs)
  , unordered ("I/uninsert " ++ show xs)
      [(middle i j, take i xs ++ drop j xs) | i <- positions, j <- positions, i < j]
      (S.uninsert xs)
  ]
  where
    positions = [1 .. length xs - 1]
    middle i j = take (j-i) (drop i xs)

partI :: [Test]
partI =
  [ check ("I/cleanUp " ++ show input) expected (S.cleanUp input)
  | (input,expected) <-
      [ ("",""), ("';.,-!?",""), ("half-baked","halfbaked")
      , ("Hen's dark - unusual bird","hens dark  unusual bird")
      , ("  TAB\tNew\nLINE  ","  tab\tnew\nline  ")
      , ("A:B_(C) 123/D+E","a:b_(c) 123/d+e"), ("ÉCOLE!","école")
      , ("That's... IT?!","thats it")
      ] ++ [("A" ++ [p] ++ "B","ab") | p <- "';.,-!?"]
  ] ++ concat (transpose inputs)
  where
    inputs = map cuts (["abcde","abcdefghi","mississippi"] ++
               [xs | n <- [0..6], xs <- sequence (replicate n "ab")])
          ++ map cuts [[1..n] | n <- [0..10 :: Int]]
          ++ [cuts (words "a sample word play")]

answers :: [[String]]
answers = ["concern","problem"] : [[s] | (s,_) <- drop 1 E.strings]

partII :: [Test]
partII =
  [ check ("II/matches tree " ++ show i ++ " " ++ show s) expected (S.matches s t)
  | (i,t,(yes,no)) <- zip3 [0::Int ..] E.trees E.strings
  , (s,expected) <- [(yes,True),(no,False)] ]
  ++ [check ("II/matches " ++ show (s,t)) expected (S.matches s t)
     | (t,yes,no) <-
       [ (Synonym "street",["road","street"],["apricot"])
       , (Synonym "the french",["le"],["el"])
       , (Synonym "zzqq",[],["zzqq"])
       , (Anagram ["mixed"] "aabc",["abca","aabc"],["abc","abbc","aabcc"])
       , (Reversal ["up"] (Synonym "street"),["daor"],["road"])
       , (Reversal ["up"] (Reversal ["up"] (Synonym "the french")),["le"],["el"])
       , (Insertion ["in"] (lit "xy") (lit "abc"),["axybc","abxyc"],["xyabc","abcxy","axbyc"])
       , (Charade [] (lit "ab") (lit "cd"),["abcd","badc"],["cdab","acbd","abc"])
       , (Reversal ["back"] (Charade [] (lit "ab") (lit "xy")),["yxba"],["baxy"])
       ]
     , (s,expected) <- [(x,True) | x <- yes] ++ [(x,False) | x <- no]]
  ++ [check ("II/matches dictionary " ++ show (key,s)) (s `elem` synonyms key)
        (S.matches s (Synonym key))
     | key <- ["new york","ornate","business","at home","diaper"]
     , s <- nub (take 5 (synonyms key) ++ ["ny","fine","xyzzy","in","nappy"])]
  ++ [unordered ("II/evaluate figure " ++ show i) expected (S.evaluate p 7)
     | (i,p,expected) <- zip3 [0::Int ..] E.figParses [[],[],["rotates"],[]]]
  ++ [unordered ("II/evaluate clue " ++ show i ++ " length " ++ show k)
        (if k == n then answers !! i else []) (S.evaluate p k)
     | (i,p,(_,n)) <- zip3 [0::Int ..] E.parses clues, k <- [n,n+12]]
  ++ [unordered "II/evaluate multiword definition and link" ["ny"]
        (S.evaluate (["new","york"],["that","is"],lit "yn") 2)
     ,unordered "II/evaluate unknown definition" []
        (S.evaluate (["zzqq"],[],lit "zzqq") 4)]
  where lit = Anagram ["mixed"]

-- A solver with Part IV enabled may produce more parses for the same clue.
core :: ParseTree -> Bool
core (HiddenWord _ _) = False
core (Reversal _ t) = core t
core (Insertion _ a b) = core a && core b
core (Charade _ a b) = core a && core b
core _ = True

rule :: String -> ([String] -> [ParseTree]) -> [(String,[ParseTree])] -> [Test]
rule name f cases =
  [unordered ("III/" ++ name ++ " " ++ show s) ts (filter core (f (words s)))
  | (s,ts) <- cases]

rules :: [Test]
rules =
  rule "parseSynonym" S.parseSynonym
    [("great",[syn "great"]),("at home",[syn "at home"]),("new york",[syn "new york"]),
     ("triangular mollusc",[]),("new toaster",[])]
  ++ rule "parseAnagram" S.parseAnagram
    [("mixed bag",[Anagram ["mixed"] "bag"]),("bag mixed",[Anagram ["mixed"] "bag"]),
     ("changed the car",[Anagram ["changed"] "thecar"]),
     ("at random zz qq",[Anagram ["at","random"] "zzqq"]),
     ("hens dark unusual",[Anagram ["unusual"] "hensdark"]),("fruit cake",[]),("mixed",[])]
  ++ rule "parseReversal" S.parseReversal
    [("go backwards",[rev "backwards" (syn "go")]),("backwards go",[rev "backwards" (syn "go")]),
     ("mixed bag",[]),("back zzqq",[]),("from east to west made",[rev "from east to west" (syn "made")]),
     ("back at home",map (rev "back") home)]
  ++ rule "parseInsertion" S.parseInsertion
    [("back in business",[ins "in" (syn "back") (syn "business")]),
     ("work around town",[ins "around" (syn "town") (syn "work")]),
     ("spot inhabited by american",[ins "inhabited by" (syn "american") (syn "spot")]),
     ("back pain",[]),("zzqq in business",[]),
     ("was back in time",[ins "in" t (syn "time") | t <- was]),
     ("was back in at home",[ins "in" t u | t <- was, u <- home])]
  ++ rule "parseCharade" S.parseCharade
    [("stop go",[cat stop go]),("stop",[]),("zzqq go",[]),
     ("stop and go",Charade ["and"] stop go : nested stop (syn "and") go),
     ("go after stop",Charade ["after"] stop go : nested go (syn "after") stop)]
  ++ rule "parseWordplay" S.parseWordplay
    [("new toaster",[Anagram ["new"] "toaster",cat (syn "new") (syn "toaster")]),
     ("at home",home),("was back",was),("zzqq",[])]
  where
    syn = Synonym
    cat = Charade []
    rev = Reversal . words
    ins = Insertion . words
    stop = syn "stop"
    go = syn "go"
    nested x y z = [cat x (cat y z),cat (cat x y) z]
    home = [syn "at home",cat (syn "at") (syn "home")]
    was = [rev "back" (syn "was"),cat (syn "was") (syn "back")]

parsing :: [Test]
parsing =
  [ unordered "III/parseClueText double definition" double (parse "business worry")
  , unordered "III/parseClueText figure" E.figParses (parse "new toaster revolves")
  , unordered "III/parseClueText unknown link" [] (parse "business zzqq worry")
  , unordered "III/parseClueText unknown definition" [] (parse "zzqq worry")
  , unordered "III/parseClueText multiword link both ways"
      [(d,["that","is"],t) | (d,_,t) <- double]
      [p | p@(_,link,_) <- parse "business that is worry", link == ["that","is"]]
  , check "III/parseClueText multiword definition" True
      ((["at","home"],[],Synonym "worry") `elem` parse "at home worry")
  , unordered "III/parseClue cleanup" E.figParses (S.parseClue ("NEW Toa-st'er, revolves!",7))
  ] ++ concat
  [ [check ("III/parseClue count " ++ show i) count (length ps)
    ,check ("III/parseClue contains example " ++ show i) True (p `elem` ps)]
  | (i,p,count) <- zip3 [0::Int ..] E.parses counts
  , let ps = filter (\(_,_,t) -> core t) (S.parseClue (clues !! i)) ]
  where
    parse = S.parseClueText . words
    double = [(["business"],[],Synonym "worry"),(["worry"],[],Synonym "business")]
    -- Counts measured independently with the supplied dictionary, excluding HiddenWord.
    counts = [2,4,8,4,39,10,5,13,15,15,5,5,425,286,38,24,45,66,13] :: [Int]

-- Preserve every distinct solution triple, including both associations of a charade.
otherParses :: Int -> [Parse]
otherParses 0 = [(["worry"],[],Synonym "business")]
otherParses 16 = [(["palace"],["for"],Charade []
  (Insertion ["in"] (Synonym "carol") (Synonym "county")) (Synonym "working"))]
otherParses 17 = [(["uncooperative"],["becomes"],Charade []
  (Charade [] (Reversal ["up"] (Synonym "fed")) (Synonym "one")) (Synonym "worker"))]
otherParses _ = []

solving :: [Test]
solving =
  [ unordered ("III/solve clue " ++ show i ++ " " ++ fst c)
      [(c,q,s) | q <- p : otherParses i, s <- answers !! i] (S.solve c)
  | (i,c,p) <- zip3 [0::Int ..] clues E.parses ]
  ++ [unordered "III/solve wrong length" [] (S.solve ("New toaster revolves",6))
     ,unordered "III/solve impossible" [] (S.solve ("Zzqq wwww",4))
     ,unordered "III/solve original clue retained"
        [(c,E.parses !! 1,"rotates")] (S.solve c)
     ,check "III/solveAll first 19" (map sort (take 19 answers)) (map sort (S.solveAll 19))]
  where c = ("NEW toaster, revolves!",7)

#ifdef TEST_PART_IV
partIV :: [Test]
partIV =
  [check ("IV/matches " ++ show (s,t)) expected (S.matches s t)
  | (t,(good,bad)) <- zip hidden (drop 19 E.strings)
  , (s,expected) <- [(good,True),(bad,False)]]
  ++ [check ("IV/matches boundaries " ++ show (s,text)) expected
        (S.matches s (HiddenWord ["in"] text))
     | (s,text,expected) <-
       [("gill","gillingham",False),("ham","gillingham",False),("gillingham","gillingham",False),
        ("ling","gillingham town",False),("ling","town gillingham",False),
        ("ar","molecular genetics",False),("arg","molecular genetics",True),
        ("bcd","ab c de",True),("bc","ab c de",False),("cd","ab c de",False)]]
  ++ [check ("IV/parseWordplay " ++ show t) True
        (t `elem` S.parseWordplay (ind ++ words text))
     | t@(HiddenWord ind text) <- hidden]
  ++ [check ("IV/solve clue " ++ show i) True
        ((c,([def],[],t),fst (E.strings !! i)) `elem` S.solve c)
     | (i,def,t) <- zip3 [19..] ["fish","boy","goddess","big","curd"] hidden
     , let c = clues !! i]
  ++ [check "IV/solveAll all 24" (map sort answers) (map sort (S.solveAll 24))]
  where
    hidden = [HiddenWord ["from"] "gillingham",HiddenWord ["hiding","in"] "fitted wardrobe",
              HiddenWord ["some"] "mother anyway",HiddenWord ["in"] "molecular genetics",
              HiddenWord ["found","in"] "vat of unpleasant"]
#endif

main :: IO ()
main = run $ partI ++ partII ++ rules ++ parsing ++ solving
#ifdef TEST_PART_IV
  ++ partIV
#endif
