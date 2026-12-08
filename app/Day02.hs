module Main where

import AoC2026 (Part (..), parseArgs, trim)
import Data.List (sortBy)
import System.Environment (getArgs)
import System.Exit (die)

instructionToInt :: Char -> Int
instructionToInt c = case c of
  'r' -> 0
  'o' -> 1
  'y' -> 2
  'g' -> 3
  'b' -> 4
  'v' -> 5
  _ -> error $ "Invalid Instruction: " ++ show c

part1 :: [Int] -> Int
part1 =
  let part1' _ d [] = d
      part1' p d (i : is) = part1' i (d + (5 + i - p) `mod` 6 + 1) is
   in part1' 0 0

part2 :: [Int] -> Int
part2 =
  let cmp a b = case compare a b of
        EQ -> EQ
        LT
          | a == 0 -> LT
          | otherwise -> GT
        GT
          | b == 0 -> GT
          | otherwise -> LT
   in part1 . sortBy cmp

main :: IO ()
main = do
  (part, path) <- getArgs >>= either die return . parseArgs
  instructions <- map instructionToInt . trim <$> readFile path
  case part of
    Part1 -> print $ part1 instructions
    Part2 -> print $ part2 instructions
