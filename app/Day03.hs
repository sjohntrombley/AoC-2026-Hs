module Main where

import AoC2026 (Part (..), parseArgs)
import Data.Set (Set, fromAscList, member)
import System.Environment (getArgs)
import System.Exit (die)

parseInput :: String -> ([[Int]], Set (Int, Int))
parseInput i =
  let trees = map (map fst . filter (('#' ==) . snd) . zip [0 ..]) $ lines i
      tree_set = fromAscList $ concat $ zipWith (map . (,)) [0 ..] trees
   in (trees, tree_set)

part1 :: [[Int]] -> Set (Int, Int) -> Int
part1 trees tree_set =
  let -- row top corner pairs
      rtcps [] = []
      rtcps (c : cs) = map (c,) cs ++ rtcps cs
      tcps = map rtcps trees
      countRowSquares r =
        let checkSquare (c0, c1) =
              let l = c1 - c0
                  r' = r + l
               in fromEnum $ member (r', c0) tree_set && member (r', c1) tree_set
         in sum . map checkSquare
   in sum $ zipWith countRowSquares [0 ..] tcps

part2 :: [[Int]] -> Set (Int, Int) -> Int
part2 trees tree_set =
  let getPossibleTopEdges _ [] = []
      getPossibleTopEdges r0 ([] : trees') = getPossibleTopEdges (r0 + 1) trees'
      getPossibleTopEdges r0 ((c0 : cs) : trees') =
        let horizontal_edges = map (\c1 -> ((r0, c0), (r0, c1))) cs
            diagonal_edges = concat . zipWith (\r1 cs' -> map (\c1 -> ((r0, c0), (r1, c1))) cs') [r0 + 1 ..] $ map (dropWhile (c0 >=)) trees'
         in horizontal_edges ++ diagonal_edges ++ getPossibleTopEdges r0 (cs : trees')
      countSquares [] = 0
      countSquares (((r0, c0), (r1, c1)) : edges) =
        let dr = r1 - r0
            dc = c1 - c0
         in fromEnum (all (`member` tree_set) [(r0 + dc, c0 - dr), (r1 + dc, c1 - dr)]) + countSquares edges
   in countSquares $ getPossibleTopEdges 0 trees

main :: IO ()
main = do
  (part, path) <- getArgs >>= either die return . parseArgs
  (trees, tree_set) <- parseInput <$> readFile path
  case part of
    Part1 -> print $ part1 trees tree_set
    Part2 -> print $ part2 trees tree_set
