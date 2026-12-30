import Data.List
import Data.Maybe

type Id = String

type State = Int

type Transition = ((State, State), Id)

type LTS = [Transition]

type Alphabet = [Id]

data Process = STOP | Ref Id | Prefix Id Process | Choice [Process] 
             deriving (Eq, Show)

type ProcessDef = (Id, Process)

type StateMap = [((State, State), State)]

------------------------------------------------------
-- PART I

lookUp :: Eq a => a -> [(a, b)] -> b
--Pre: The item is in the table
lookUp key itemList
  = head [ val | (k, val) <- itemList, k == key]

states :: LTS -> [State]
states lts
  = nub stateList
    where
      stateList = foldr (\((s1, s2), _) acc -> s1 : s2 : acc) [] lts

transitions :: State -> LTS -> [Transition]
transitions state lts
  = [ ((s1, s2), id) | ((s1, s2), id) <- lts, s1 == state]       
    

alphabet :: LTS -> Alphabet
alphabet lts
  = nub [ id | ((_, _), id) <- lts]

------------------------------------------------------
-- PART II

actions :: Process -> [Id]
actions STOP = []
actions (Ref id) = []
actions (Prefix id process) = id : actions process
actions (Choice proList) = concatMap actions proList

accepts :: [Id] -> [ProcessDef] -> Bool
--Pre: The first item in the list of process definitions is
--     that of the start process.
accepts trace proList@(p:remaining)
  = go trace (snd p)
    where
      go [] _ = True
      go idList (Ref id) = go idList (lookUp id proList)
      go (i:idList) (Prefix id process)
        | id == i = go idList process
        | otherwise = False
      go idList (Choice proList) = or (map (go idList) proList)
      go _ _ = False


------------------------------------------------------
-- PART III

--composeTransitions :: Transition -> Transition 
--                   -> Alphabet -> Alphabet 
--                   -> StateMap 
--                   -> [Transition]
--Pre: The first alphabet is that of the LTS from which the first transition is
--     drawn; likewise the second.
--Pre: All (four) pairs of source and target states drawn from the two transitions
--     are contained in the given StateMap.
composeTransitions ((s, t), a) ((s', t'), a') a1 a2 m
  | a == a' = [((ss'I, lookUp (t, t') m), a)]
  | a `elem` a2 && a' `elem` a1 = []
  | a' `elem` a1 = [((ss'I, ts'I), a)]
  | a `elem` a2 = [((ss'I, st'I), a')]
  | otherwise = [((ss'I, ts'I), a), ((ss'I, st'I), a')]
    where
      ss'I = lookUp (s, s') m
      ts'I = lookUp (t, s') m
      st'I = lookUp (s, t') m

pruneTransitions :: [Transition] -> LTS
pruneTransitions transitionList
  = nub (visit 0 [])
    where
      visit state seenList = newTransitions ++ concatMap (\to -> visit to (state : seenList)) toList
        where 
          newTransitions = transitions state transitionList
          toList = [ to | ((_, to), _) <- newTransitions, not (to `elem` (state : seenList))]
          

------------------------------------------------------
-- PART IV

compose :: LTS -> LTS -> LTS
compose lts1 lts2
  = pruneTransitions allTransitions
    where
      s1List = states lts1
      s2List = states lts2
      mapping = [((s1List !! i, s2List !! j), i * (length s2List) + j) | i <- [0..(length s1List - 1)], j <- [0..(length s2List - 1)]]
      a1List = alphabet lts1
      a2List = alphabet lts2
      allTransitions = concat [compose' s s' | s <- s1List, s' <- s2List]
      compose' s1 s2
        | [] <- left, [] <- right = []
        | [] <- left = concat [composeTransitions ((s1, s1), "$") r a1List ("$":a2List) mapping | r <- right]
        | [] <- right = concat [composeTransitions l ((s2, s2), "$'") ("$'":a1List) a2List mapping | l <- left]
        | otherwise = concat [composeTransitions l r a1List a2List mapping | l <- left, r <- right]
          where
            left = transitions s1 lts1
            right = transitions s2 lts2 

------------------------------------------------------
-- PART V

buildLTS :: [ProcessDef] -> LTS
-- Pre: All process references (Ref constructor) have a corresponding
--      definition in the list of ProcessDefs.
buildLTS 
  = undefined

------------------------------------------------------
-- Sample process definitions...

vendor, clock, play, maker, user, p, q, switch, off, on :: ProcessDef

vendor 
  = ("VENDOR", Choice [Prefix "red"  (Prefix "coffee" (Ref "VENDOR")),
                       Prefix "blue" (Prefix "tea" (Ref "VENDOR")),
                       Prefix "off" STOP])

clock 
  = ("CLOCK", Prefix "tick" (Prefix "tock" (Ref "CLOCK")))

play 
  = ("PLAY", Choice [Prefix "think" (Prefix "move" (Ref "PLAY")), 
                     Prefix "end" STOP])

maker 
  = ("MAKER", Prefix "make" (Prefix "ready" (Ref "MAKER")))

user  
  = ("USER",  Prefix "ready" (Prefix "use" (Ref "USER")))

p = ("P", Prefix "a" (Prefix "b" (Prefix "c" STOP)))

q = ("Q",  Prefix "d" (Prefix "c" (Prefix "b" (Ref "Q"))))

switch 
  = ("SWITCH", Ref "OFF")

off 
  = ("OFF", Choice [Prefix "on" (Ref "ON")])

on  
  = ("ON",  Choice [Prefix "off" (Ref "OFF")])

------------------------------------------------------
-- Sample LTSs...

vendorLTS, clockLTS, playLTS, clockPlayLTS, makerLTS, userLTS, makerUserLTS, 
  pLTS, qLTS, pqLTS, switchLTS :: LTS

vendorLTS 
  = [((0,1),"off"),((0,2),"blue"),((0,3),"red"),((2,0),"tea"),((3,0),"coffee")]

clockLTS 
  = [((0,1),"tick"),((1,0),"tock")]

playLTS 
  = [((0,1),"end"),((0,2),"think"),((2,0),"move")]

clockPlayLTS 
  = [((0,1),"end"),((1,4),"tick"),((4,1),"tock"),((0,3),"tick"),
     ((3,4),"end"),((3,0),"tock"),((3,5),"think"),((5,3),"move"),
     ((5,2),"tock"),((2,0),"move"),((2,5),"tick"),((0,2),"think")]

makerLTS 
  = [((0,1),"make"),((1,0),"ready")]

userLTS 
  = [((0,1),"ready"),((1,0),"use")]

makerUserLTS 
  = [((0,2),"make"),((2,1),"ready"),((1,0),"use"),((1,3),"make"),((3,2),"use")]

pLTS 
  = [((0,1),"a"),((1,2),"b"),((2,3),"c")]

qLTS 
  = [((0,1),"d"),((1,2),"c"),((2,0),"b")]

pqLTS 
  = [((0,1),"d"),((1,4),"a"),((0,3),"a"),((3,4),"d")]

switchLTS 
  = [((0,1),"on"),((1,0),"off")]

