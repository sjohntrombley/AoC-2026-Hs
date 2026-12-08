module Main where

import AoC2026 (Part(..), parseArgs)

import Data.IntMap.Strict (IntMap, empty, foldlWithKey, insertWith)
import Data.List (foldl1')
import System.Environment (getArgs)
import System.Exit (die)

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
