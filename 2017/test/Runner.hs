module Runner (Test, check, unordered, close, run) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM, unless, when)
import Data.List (sort)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.Timeout (timeout)

-- A lazy diagnostic lets us catch errors and timeouts for each case separately.
type Test = (String, String)

check :: (Eq a, Show a) => String -> a -> a -> Test
check name expected actual =
  (name, if actual == expected then "" else mismatch expected actual)

unordered :: (Ord a, Show a) => String -> [a] -> [a] -> Test
unordered name xs ys = check name (sort xs) (sort ys)

close :: String -> Double -> Double -> Test
close name expected actual =
  (name, if abs (actual - expected) <= 1e-9 then "" else mismatch expected actual)

mismatch :: Show a => a -> a -> String
mismatch expected actual = "expected " ++ show expected ++ "\n      got " ++ show actual

runCase :: Test -> IO (String, String)
runCase (name, message) = do
  let detail = take 1600 message
  outcome <- try (timeout 2000000 (evaluate (length detail)))
  pure (name, case outcome :: Either SomeException (Maybe Int) of
    Left err -> takeWhile (/= '\n') (displayException err)
    Right Nothing -> "timed out after 2s"
    Right (Just _) -> detail)

run :: [(String, String, [Test])] -> IO ()
run groups = do
  args <- getArgs
  let filters = filter (/= "--all") args
      keys = concat [[part,fun] | (part,fun,_) <- groups]
      selected (part,fun,_) = null filters || elem part filters || elem fun filters
  unless (all (flip elem keys) filters) $
    die "Use part 1-4 or exact function names, e.g. cabal test --test-options=\"nodes evalTree\""
  counts <- forM (filter selected groups) $ \(part,fun,cases) -> do
    results <- mapM runCase cases
    let failures = filter (not . null . snd) results
        total = length results
        passed = total - length failures
        shown = if elem "--all" args then failures else take 3 failures
        status = if passed == total then "PASS" else "FAIL"
    putStrLn (status ++ "  Part " ++ part ++ "  " ++ fun ++ "  " ++ score passed total)
    if all ((== "Prelude.undefined") . snd) results && not (elem "--all" args)
      then putStrLn "    undefined (function or dependency)"
      else do
        mapM_ (\(name,msg) -> putStrLn ("    " ++ name ++ " -- " ++ msg)) shown
        when (length failures > length shown) $
          putStrLn ("    See all failures with cabal test --test-options=\"" ++ fun ++ " --all\"")
    pure (passed,total)
  let (passed,total) = (sum (map fst counts), sum (map snd counts))
  putStrLn ("Total: " ++ score passed total ++ " passed")
  unless (passed == total) exitFailure
  where score p n = show p ++ "/" ++ show n
