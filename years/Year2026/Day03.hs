module Year2026.Day03 (solve) where

import Maze (Point)
import Parsers (Parser)
import Text.Megaparsec
import Text.Megaparsec.Char (char, eol)
import Data.HashSet (HashSet, fromList, member, toList)

-- The positions of the trees, as (row, column).
type Input = HashSet Point

parseInput :: Parser Input
parseInput = do
  rows <- some (char '.' <|> char '#') `sepEndBy1` eol
  return $ fromList [(r, c) | (r, row) <- zip [0 ..] rows, (c, '#') <- zip [0 ..] row]

-- A move of some rows down and some columns right.
type Step = (Int, Int)

-- The step that takes the first point to the second.
stepBetween :: Point -> Point -> Step
stepBetween (r, c) (r', c') = (r' - r, c' - c)

move :: Step -> Point -> Point
move (dr, dc) (r, c) = (r + dr, c + dc)

-- A step turned by 90 degrees.
turn :: Step -> Step
turn (dr, dc) = (dc, -dr)

-- The other two corners of the square whose first side runs from p to q:
-- turn that side by 90 degrees and take it from both ends.
otherCorners :: Point -> Point -> [Point]
otherCorners p q = map (move (turn (stepBetween p q))) [p, q]

-- Counts the squares whose first side joins two trees and whose other two
-- corners are trees as well.
countSquares :: (Point -> Point -> Bool) -> HashSet Point -> Int
countSquares isFirstSide ts = length (filter isSquare firstSides)
  where
    pts = toList ts
    firstSides = [(p, q) | p <- pts, q <- pts, isFirstSide p q]
    isSquare (p, q) = all (`member` ts) (otherCorners p q)

-- Which pairs of trees count as the first side of a square. Each square has
-- exactly one side that passes, so each square is counted once.
aligned, rotated :: Point -> Point -> Bool
aligned (r, c) (r', c') = r' == r && c' > c
rotated (r, c) (r', c') = r' >= r && c' > c

-- |
-- >>> part1 parsedExample
-- Part 1: 0
part1 :: Input -> IO ()
part1 input = do
  putStr "Part 1: "
  print $ countSquares aligned input

-- |
-- >>> part2 parsedExample
-- Part 2: 0
part2 :: Input -> IO ()
part2 input = do
  putStr "Part 2: "
  print $ countSquares rotated input

solve :: FilePath -> IO ()
solve filePath = do
  contents <- readFile filePath
  case parse parseInput filePath contents of
    Left eb -> putStr (errorBundlePretty eb)
    Right input -> do
      part1 input
      part2 input
