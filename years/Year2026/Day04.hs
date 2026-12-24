{- HLINT ignore "Replace case with fromMaybe" -}
{- HLINT ignore "Avoid lambda" -}
module Year2026.Day04 (solve) where

import Parsers (Parser)
import Text.Megaparsec (parse, errorBundlePretty, oneOf, some, sepEndBy1)
import Text.Megaparsec.Char (eol)
import Data.List (find, nub, transpose)
import Control.Lens ((&))
import Data.List.Split (chunksOf)


type Input = [String]

parseInput :: Parser Input
parseInput = some (oneOf "roygbv?") `sepEndBy1` eol

sequences :: String -> [String]
sequences xs = map (`take` xs) [1 .. length xs]

testSequenceLength :: String -> Int -> Bool
testSequenceLength xs n = let
  chunks = chunksOf n xs
  charsInEachSlot = transpose chunks
  in all (\slot -> length (nub (filter (/= '?') slot)) <= 1) charsInEachSlot

findShortestSequence :: String -> Int
findShortestSequence xs = let
  sqs = sequences xs
  in find (\sq -> testSequenceLength xs (length sq)) sqs & maybe 0 length

part1 :: Input -> IO ()
part1 input = do
  putStr "Part 1: "
  print $ sum $ map findShortestSequence input

-- |
-- >>> part2 parsedExample
-- Part 2: 0
part2 :: Input -> IO ()
part2 input = do
  putStr "Part 2: "
  print $ findShortestSequence (concat input)

solve :: FilePath -> IO ()
solve filePath = do
  contents <- readFile filePath
  case parse parseInput filePath contents of
    Left eb -> putStr (errorBundlePretty eb)
    Right input -> do
      part1 input
      part2 input
