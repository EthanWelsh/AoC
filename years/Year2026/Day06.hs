{- HLINT ignore "Use head" -}
module Year2026.Day06 (solve) where

import Control.Monad (void)
import Parsers (Parser)
import Text.Megaparsec (eof, errorBundlePretty, parse, sepBy, sepEndBy)
import Text.Megaparsec.Char (char, eol)
import qualified Text.Megaparsec.Char.Lexer as L
import Graph
import Data.List (find)
import Data.Maybe (fromJust)
import Search (bfs)
import Matrix (Point)
import Data.HashSet (HashSet, intersection)
import qualified Data.HashSet as HashSet

type Input = Graph Int

parseLine :: Parser (Int, [Int])
parseLine = do
  a <- L.decimal
  void $ char '-'
  bs <- L.decimal `sepBy` char ','
  return (a, bs)

parseInput :: Parser Input
parseInput = makeBidirectional . graphFromList <$> parseLine `sepEndBy` eol <* eof

allEqual :: Eq a => [a] -> Bool
allEqual []     = True
allEqual (x:xs) = all (== x) xs

isEdge :: Ord a => Graph a -> a -> Bool
isEdge g n = length (neighbors g n) == 2

-- Steps to the nearest node with exactly two neighbors.
distanceToEdge :: Ord a => Graph a -> a -> Maybe Int
distanceToEdge g = bfs (neighbors g) (isEdge g)

isMiddle :: Ord a => Graph a -> a -> Bool
isMiddle g n = not (isEdge g n) && allEqual (map (distanceToEdge g) (neighbors g n))

-- |
-- >>> part1 parsedExample
-- Part 1: 0
part1 :: Input -> IO ()
part1 input = do
  putStr "Part 1: "
  print $ fromJust $ find (isMiddle input) (nodes input)

-- Fewest wires between two lights, by breadth-first search.
distanceFrom :: Ord a => Graph a -> a -> a -> Int
distanceFrom g target current = fromJust (bfs (neighbors g) (== target) current)

-- Cartesian distance between two points on a grid.
cartesianDistance :: Point -> Point -> Int
cartesianDistance (ra, ca) (rb, cb) = abs (ra - rb) + abs (ca - cb)

-- Figure out the step size using two known reference points.
computeStepSize :: Graph Int -> (Int, Point) -> (Int, Point) -> Int
computeStepSize g (a, ap) (b, bp) = let
  stepDistance = distanceFrom g a b
  pointDistance = cartesianDistance ap bp
  in pointDistance `div` stepDistance

-- Find all points that appear the right number of steps away from the given reference point.
allPointsWithStepDistance :: Point -> Int -> Int -> HashSet Point
allPointsWithStepDistance p stepCount stepSize = let
  rs = [0..stepCount]
  cs = [stepCount, stepCount - 1..0]
  delta (r, c) (rd, cd) = (r + (stepSize * rd), c + (stepSize * cd))
  ne = zip rs cs
  se = zip (map negate rs) cs
  sw = zip (map negate rs) (map negate cs)
  nw = zip rs (map negate cs)
  offsets = concat [ne, se, sw, nw]
  points = map (delta p) offsets
  in HashSet.fromList points

-- The points that are the right number of steps from every reference light.
candidates :: Graph Int -> Int -> [(Int, Point)] -> Int -> HashSet Point
candidates g stepSize refs light = foldr1 intersection [allPointsWithStepDistance p (distanceFrom g light ref) stepSize | (ref, p) <- refs]

-- Every light that the references pin down to a single point.
placed :: Graph Int -> Int -> [(Int, Point)] -> [(Int, Point)]
placed g stepSize refs = [(light, p) | light <- nodes g, [p] <- [HashSet.toList (candidates g stepSize refs light)]]

-- |
-- >>> part2 parsedExample
-- Part 2: 0
part2 :: Input -> IO ()
part2 input = do
  let goal = 2026
  let knownPoints = [(1, (47, 30)), (2, (29, 59)), (3, (56, 35))]
  let stepSize = computeStepSize input (knownPoints !! 0) (knownPoints !! 1)
  putStr "Part 2: "
  case HashSet.toList (candidates input stepSize (placed input stepSize knownPoints) goal) of
    [(x, y)] -> putStrLn (show x ++ "," ++ show y)
    points -> putStrLn ("no single position: " ++ show points)

solve :: FilePath -> IO ()
solve filePath = do
  contents <- readFile filePath
  case parse parseInput filePath contents of
    Left eb -> putStr (errorBundlePretty eb)
    Right input -> do
      part1 input
      part2 input
