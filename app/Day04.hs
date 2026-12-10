module Main where

import AoC2026 (Part (..), parseArgs)
import Control.Monad (foldM)
import Data.Maybe (fromJust, isNothing)
import System.Environment (getArgs)
import System.Exit (die)

parseInput :: String -> [String]
parseInput = lines

getMinimumInstructions :: String -> String
getMinimumInstructions barcode =
  let coerceInstruction i c = case () of
        _
          | i == c || c == '?' -> Just i
          | i == '?' -> Just c
          | otherwise -> Nothing
      checkWindow instructions window = do
        instructions' <- sequence $ zipWith coerceInstruction instructions window
        pure $ instructions' ++ drop (length instructions') instructions
      getWindows _ [] = []
      getWindows n barcode' = let (window, barcode'') = splitAt n barcode' in window : getWindows n barcode''
      tryWindowSize barcode' n = foldM checkWindow (replicate n '?') $ getWindows n barcode'
   in fromJust $ head $ dropWhile isNothing $ map (tryWindowSize barcode) [1 ..]

part1 :: [String] -> Int
part1 = sum . map (length . getMinimumInstructions)

part2 :: [String] -> Int
part2 = length . getMinimumInstructions . concat

main :: IO ()
main = do
  (part, path) <- getArgs >>= either die return . parseArgs
  barcodes <- parseInput <$> readFile path
  case part of
    Part1 -> print $ part1 barcodes
    Part2 -> print $ part2 barcodes
