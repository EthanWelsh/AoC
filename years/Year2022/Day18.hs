{-# LANGUAGE OverloadedStrings #-}

module Year2022.Day18 (solve) where

{- ORMOLU_DISABLE -}
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as Set
import Control.Monad (void)
import Algorithm.Search
import Data.Void
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
{- ORMOLU_ENABLE -}

-- $setup
-- >>> import qualified Data.Text.IO as TIO
-- >>> import Text.Megaparsec (parse)
-- >>> import System.IO.Unsafe (unsafePerformIO)
-- >>> let example = unsafePerformIO $ TIO.readFile "years/Year2022/input/sample/Day18.txt"
-- >>> let Right parsedExample = parse inputParser "" example
-- >>> partA parsedExample
-- 64
-- >>> partB parsedExample
-- 58

type Parser = Parsec Void T.Text

------------ PARSER ------------
pointParser :: Parser Point
pointParser = do
  x <- L.decimal
  void $ char ','
  y <- L.decimal
  void $ char ','
  z <- L.decimal
  return (x, y, z)

inputParser :: Parser Input
inputParser = do
  points <- pointParser `sepEndBy` eol
  return points

------------ TYPES ------------
type Point = (Int, Int, Int)

type Input = [Point]

data Direction = North | South | East | West | Up | Down

type OutputA = Int

type OutputB = Int

------------ PART A ------------
-- X: left and right
-- Y: forward and backward
-- Z: up and down
movePoint :: Point -> Direction -> Point
movePoint (x, y, z) North = (x, y + 1, z)
movePoint (x, y, z) South = (x, y - 1, z)
movePoint (x, y, z) East = (x + 1, y, z)
movePoint (x, y, z) West = (x - 1, y, z)
movePoint (x, y, z) Up = (x, y, z + 1)
movePoint (x, y, z) Down = (x, y, z - 1)

openFacesFromPoint :: Set Point -> Point -> [Point]
openFacesFromPoint points point =
  let faces = map (movePoint point) [North, South, East, West, Up, Down]
   in filter (not . (`elem` points)) faces

openFaces :: Set Point -> [Point]
openFaces points = concatMap (openFacesFromPoint points) points

partA :: Input -> OutputA
partA input = length $ openFaces (Set.fromList input)

------------ PART B ------------
manhattanDistance :: Point -> Point -> Int
manhattanDistance (x1, y1, z1) (x2, y2, z2) = abs (x1 - x2) + abs (y1 - y2) + abs (z1 - z2)

neighbors :: Set Point -> Point -> [Point]
neighbors rock point =
  let points = map (movePoint point) [North, South, East, West, Up, Down]
   in filter (not . (`elem` rock)) points

reachableFromOutside :: Set Point -> Point -> Bool
reachableFromOutside rock p =
  let goal = (0, 0, 0)
   in isJust $ aStar (neighbors rock) (\_ _ -> 1) (manhattanDistance goal) (== goal) p

partB :: Input -> OutputB
partB input =
  let rock = Set.fromList input
      open = openFaces rock
   in length $ filter (reachableFromOutside rock) open

------------ SOLVE ------------
solve :: FilePath -> IO ()
solve filePath = do
  contents <- TIO.readFile filePath
  case parse inputParser filePath contents of
    Left eb -> putStr (errorBundlePretty eb)
    Right input -> do
      putStr "Part 1: "
      print $ partA input
      putStr "Part 2: "
      print $ partB input
