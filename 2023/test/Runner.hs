module Runner (Test, check, unordered, run) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM, unless, when)
import Data.List (groupBy, isInfixOf, isPrefixOf, sort)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.Timeout (timeout)

data Test = Test String Bool String

check :: (Eq a, Show a) => String -> a -> a -> Test
check name expected actual = Test name (expected == actual)
  ("expected " ++ show expected ++ "\n    actual   " ++ show actual)

-- Ignore order but retain multiplicity, e.g. structurally distinct parses.
unordered :: (Ord a, Show a) => String -> [a] -> [a] -> Test
unordered name xs ys = check name (sort xs) (sort ys)

testName :: Test -> String
testName (Test name _ _) = name

groupName :: Test -> String
groupName = takeWhile (/= ' ') . testName

-- Force even the failure message within the timeout. Lazy tails can throw too.
result :: Test -> IO (Maybe String)
result (Test _ ok details) = do
  r <- try (timeout 3000000 action) :: IO (Either SomeException (Maybe (Maybe String)))
  return $ case r of
    Left e -> Just ("ERROR " ++ takeWhile (/= '\n') (displayException e))
    Right Nothing -> Just "TIMEOUT (3s)"
    Right (Just x) -> x
  where
    action = if ok then return Nothing else do
      let msg = "FAIL " ++ take 600 details
      _ <- evaluate (length msg)
      return (Just msg)

run :: [Test] -> IO ()
run tests = do
  args <- getArgs
  let filters = filter (not . isPrefixOf "--") args
      unknown = filter (\x -> "--" `isPrefixOf` x && x `notElem` ["--list","--verbose","--quiet"]) args
      matches t f = if any (`isPrefixOf` f) ["I/","II/","III/","IV/"]
                    then f `isPrefixOf` testName t else f `isInfixOf` testName t
      selected = [t | t <- tests, null filters || any (matches t) filters]
      verbose = "--verbose" `elem` args
  unless (null unknown) (die ("Unknown options: " ++ unwords unknown))
  when (null selected) (die "No matching tests. Use --list or enable Part IV with -fpartiv.")
  if "--list" `elem` args then mapM_ (putStrLn . testName) selected else do
    passed <- forM (groupBy (\a b -> groupName a == groupName b) selected) $ \ts@(first:_) -> do
      results <- forM ts $ \t -> do
        failure <- result t
        when verbose $ putStrLn (testName t ++ "  " ++ maybe "PASS" id failure)
        return (testName t, failure)
      let failures = [name ++ "  " ++ msg | (name, Just msg) <- results]
          count = length ts - length failures
      when (count < length ts || "--quiet" `notElem` args) $
        putStrLn (groupName first ++ "  " ++ show count ++ "/" ++ show (length ts))
      unless verbose $ mapM_ (putStrLn . ("  " ++)) (take 2 failures)
      return count
    putStrLn ("Total: " ++ show (sum passed) ++ "/" ++ show (length selected) ++ " passed")
    unless (sum passed == length selected) exitFailure
