module AoC2026 (Part(..), parseArgs, trim) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd)

data Part = Part1 | Part2

parseArgs :: [String] -> Either String (Part, String)
parseArgs ["-1", path_string] = Right (Part1, path_string)
parseArgs ["-2", path_string] = Right (Part2, path_string)
parseArgs [part_string, _] = Left $ "Expected -1 or -2 as first argument, got " ++ part_string
parseArgs args = Left $ "Expected 2 arguments, got " ++ (show $ length args)

trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace
