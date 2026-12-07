module Main where

-- import qualified MyLib (someFunc)
import Data.IntMap.Strict (IntMap, empty, foldlWithKey, insertWith)
import Data.List (foldl1')
import System.Environment (getArgs)
import System.Exit (die)

data Part = Part1 | Part2

parseArgs :: [String] -> Either String (Part, String)
parseArgs ["-1", path_string] = Right (Part1, path_string)
parseArgs ["-2", path_string] = Right (Part2, path_string)
parseArgs [part_string, _] = Left $ "Expected -1 or -2 as first argument, got " ++ part_string
parseArgs args = Left $ "Expected 2 arguments, got " ++ (show $ length args)

part1 :: [Int] -> Int
part1 ids =
  let id_counts :: IntMap Int = foldl' (\m i -> insertWith (+) i 1 m) empty ids

      insertId best_ids@[(_, c), _, _] i' c'
        | c' > c = insertHelper (drop 1 best_ids) i' c'
        | otherwise = best_ids
      insertId best_ids i' c' = insertHelper best_ids i' c'
      insertHelper [] i' c' = [(i', c')]
      insertHelper bids@(wbid@(_, c) : bids') i' c'
        | c' <= c = (i', c') : bids
        | otherwise = wbid : insertHelper bids' i' c'
   in foldl1' (*) $ map fst $ foldlWithKey insertId [] id_counts

part2 :: [Int] -> Int
part2 ids =
  let id_counts :: IntMap Int = foldl' (\m i -> insertWith (+) i 1 m) empty ids
      insertId best_ids@[(_, c), _, _] i' c'
        | c' < c = insertHelper (drop 1 best_ids) i' c'
        | otherwise = best_ids
      insertId best_ids i' c' = insertHelper best_ids i' c'
      insertHelper [] i' c' = [(i', c')]
      insertHelper bids@(wbid@(_, c) : bids') i' c'
        | c' >= c = (i', c') : bids
        | otherwise = wbid : insertHelper bids' i' c'
   in foldl1' (*) $ map fst $ foldlWithKey insertId [] id_counts

main :: IO ()
main = do
  (part, path) <- getArgs >>= either die return . parseArgs
  ids :: [Int] <- readFile path >>= return . map read . lines
  case part of
    Part1 -> print $ part1 ids
    Part2 -> print $ part2 ids
