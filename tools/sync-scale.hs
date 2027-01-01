module Main (main) where

import           Data.Char          (toLower)
import           System.Environment (getArgs)
import           System.Exit        (exitFailure)

import           Tox.Sync.Scale

parseTier :: String -> Maybe Tier
parseTier s = case map toLower s of
  "small"  -> Just Small
  "medium" -> Just Medium
  "large"  -> Just Large
  _        -> Nothing

main :: IO ()
main = do
  args <- getArgs
  let tiers = case args of
        [] -> [Small, Medium, Large]
        _  -> [t | a <- args, Just t <- [parseTier a]]
      tiers' = if null tiers then [Small, Medium, Large] else tiers
      scenarios = case [a | a <- args, parseTier a == Nothing] of
        []     -> allScenarios
        wanted -> filter (\(n, _) -> n `elem` wanted) allScenarios
  results <- sequence [runScenario name fn tier | (name, fn) <- scenarios, tier <- tiers']
  putStr (formatTable results)
  let failed = filter (not . null . srViolations) results
  if null failed
    then pure ()
    else do
      putStrLn ("\n" <> show (length failed) <> " scenario(s) reported invariant violations.")
      exitFailure
