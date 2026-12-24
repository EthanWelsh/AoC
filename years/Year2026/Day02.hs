module Year2026.Day02 (solve) where

import Parsers (Parser)
import Text.Megaparsec (parse, some, oneOf, optional, eof, errorBundlePretty)
import Text.Megaparsec.Char (eol)
import Data.List (elemIndex, maximumBy)
import Data.Maybe (fromJust)
import qualified Data.Map as Map
import Data.Function (on)

type Input = String

parseInput :: Parser Input
parseInput = some (oneOf "roygbv") <* optional eol <* eof

step :: Char -> Char -> Int
step x y = let
    xi = fromJust $ elemIndex x "roygbv"
    yi = fromJust $ elemIndex y "roygbv"
    in if xi == yi then 6 else if xi < yi then yi - xi else 6 - xi + yi

steps :: String -> [(Char, Char)]
steps [] = []
steps [_] = []
steps (x:y:xs) = (x,y) : steps (y:xs)

-- |
-- >>> part1 parsedExample
-- WAS Part 1: 0
-- NOW TODO
part1 :: Input -> IO ()
part1 input = do
  putStr "Input:"
  putStrLn input
  putStr "Part 1: "
  print $ sum (map (uncurry step) (steps ('r':input)))

getMap :: String -> Map.Map Char Int
getMap input = Map.fromListWith (+) [(c, 1) | c <- input]

updateMap :: Map.Map Char Int -> Char -> Map.Map Char Int
updateMap m c = Map.updateWithKey (\k v -> if v == 1 then Nothing else Just (v - 1)) c m

step2 :: Map.Map Char Int -> Char -> Int
step2 m c
  | null m = 0
  | otherwise = step c next + step2 (updateMap m next) next
  where
    next = maximumBy (compare `on` step c) (Map.keys m)
-- |
-- >>> part2 parsedExample
-- Part 2: 0
part2 :: Input -> IO ()
part2 input = do
  putStr "Part 2: "
  print $ step2 (getMap input) 'r'

solve :: FilePath -> IO ()
solve filePath = do
  contents <- readFile filePath
  case parse parseInput filePath contents of
    Left eb -> putStr (errorBundlePretty eb)
    Right input -> do
      part1 input
      part2 input
