module Year2026.Day10 (solve) where

import Algorithm.Search (dijkstra, aStar)
import Data.Function.Memoize (memoize)
import Data.Maybe (fromJust)
import Maze
import Parsers (Parser)
import Text.Megaparsec (eof, errorBundlePretty, oneOf, parse, sepEndBy1, some)
import Text.Megaparsec.Char (eol)

type Input = [Maze Char]

parseInput :: Parser Input
parseInput = parseMaze (oneOf "#.@S") `sepEndBy1` some eol <* eof

openNeighbors :: Maze Char -> Point -> [Point]
openNeighbors m = filter (\p -> getPoint m p /= '#') . neighbors4 m

solveRobot :: Maze Char -> Point -> Int
solveRobot m start = fst . fromJust $ dijkstra (openNeighbors m) (\_ _ -> 1) (\p -> getPoint m p == 'S') start

solveMaze :: Maze Char -> Int
solveMaze m = sum $ map (solveRobot m) (findPoints m (== '@'))

-- |
-- >>> part1 parsedExample
-- Part 1: 0
part1 :: Input -> IO ()
part1 input = do
  putStr "Part 1: "
  print $ product $ map solveMaze input

moveRobot :: Maze Char -> Direction -> Point -> Point
moveRobot m d p = if newPointTile `elem` ['@', '.', 'S'] then newPoint else p
  where
    newPoint = movePoint p d
    newPointTile = getPoint m newPoint

broadcastDirection :: Maze Char -> [Point] -> Direction -> [Point]
broadcastDirection m robots d = map (moveRobot m d) robots

isGoal :: Maze Char -> [Point] -> Bool
isGoal m = all ((=='S') . getPoint m)

neighbors :: Maze Char -> [Point] -> [[Point]]
neighbors m robots = map (broadcastDirection m robots) [North, South, East, West]

heuristic :: Maze Char -> [Point] -> Int
heuristic m = maximum . map dist
  where
    dist = memoize (solveRobot m)

solveMaze2 :: Maze Char -> Int
solveMaze2 m = fst . fromJust $ aStar (neighbors m) (\_ _ -> 1) (heuristic m) (isGoal m) robots
  where
    robots = findPoints m (== '@')

-- |
-- >>> part2 parsedExample
-- Part 2: 0
part2 :: Input -> IO ()
part2 input = do
  putStr "Part 2: "
  print $ product $ map solveMaze2 input

solve :: FilePath -> IO ()
solve filePath = do
  contents <- readFile filePath
  case parse parseInput filePath contents of
    Left eb -> putStr (errorBundlePretty eb)
    Right input -> do
      part1 input
      part2 input
