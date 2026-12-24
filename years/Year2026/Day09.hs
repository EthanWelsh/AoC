module Year2026.Day09 (solve) where

import Maze (Maze, mazeFromList, Point, Direction (..), getPoint, inBounds, movePoint, setPoint, allPoints, findPoints, neighbors4)
import Parsers (Parser)
import Pipes (Tile (..), parseTile, acceptsFromDirs, goesToDirs, step)
import Text.Megaparsec (eof, errorBundlePretty, parse, sepEndBy1, some)
import Text.Megaparsec.Char (eol)
import Graph (buildGraphBidi, connectedComponents)
import Data.Foldable (find)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set, toList)

type Input = Maze Tile

parseInput :: Parser Input
parseInput = mazeFromList <$> some parseTile `sepEndBy1` eol <* eof

-- The directions in which the neighbouring square is on the board and
-- passes the test.
directionsWhere :: (Direction -> Tile -> Bool) -> Maze Tile -> Point -> [Direction]
directionsWhere ok m p = [d | d <- [North, East, South, West], let pp = movePoint p d, inBounds m pp, ok d (getPoint m pp)]

-- Whether a tile reached by moving in the given direction is a known trace
-- that connects back.
pointsBack :: Direction -> Tile -> Bool
pointsBack d t = t /= Ground && d `elem` acceptsFromDirs t

-- Directions a square must connect in: the neighbour is a known trace
-- pointing at it.
mustDirections :: Maze Tile -> Point -> [Direction]
mustDirections = directionsWhere pointsBack

-- Directions a square could connect in: the neighbour is still damaged, or
-- is a known trace pointing at it.
openDirections :: Maze Tile -> Point -> [Direction]
openDirections = directionsWhere (\d t -> t == Ground || pointsBack d t)

traces :: [Tile]
traces = [Vertical, Horizontal, NE, NW, SW, SE]

-- The shapes whose two sides are both among the given directions.
tilesFromDirection :: [Direction] -> [Tile]
tilesFromDirection dirs = [t | t <- traces, all (`elem` dirs) (goesToDirs t)]

-- Every tile a square could be. A known square can only be itself. A damaged
-- square can be any shape that opens only towards sides it could connect on
-- and that reaches every neighbour already pointing at it.
possibleTiles :: Maze Tile -> Point -> [Tile]
possibleTiles m p
  | getPoint m p /= Ground = [getPoint m p]
  | otherwise = [t | t <- tilesFromDirection (openDirections m p), all (`elem` goesToDirs t) (mustDirections m p)]

-- The tile for a square, when only one is possible.
resolveTile :: Maze Tile -> Point -> Maybe Tile
resolveTile m p = case possibleTiles m p of
  [t] -> Just t
  _ -> Nothing

-- Fills in every damaged square that the board as it stands settles.
resolveKnownTiles :: Maze Tile -> Maze Tile
resolveKnownTiles m = foldr fill m (findPoints m (== Ground))
  where
    fill p acc = maybe acc (setPoint acc p) (resolveTile m p)

converge :: Eq a => (a -> a) -> a -> a
converge f x
  | x == x'   = x
  | otherwise = converge f x'
  where x' = f x

resolveAllKnowableTiles :: Maze Tile -> Maze Tile
resolveAllKnowableTiles = converge resolveKnownTiles

-- Microseconds to print one trace, before its position is counted. Damaged
-- traces and obstructions take none.
baseTime :: Tile -> Int
baseTime Vertical = 2
baseTime Horizontal = 3
baseTime SE = 5
baseTime SW = 7
baseTime NE = 11
baseTime NW = 13
baseTime _ = 0

-- Starts at 1 in the top-left corner, and grows by 1 for each row down and
-- by 1000 for each column across.
positionFactor :: Point -> Int
positionFactor (r, c) = 1 + r + 1000 * c

-- Microseconds to print every known trace on the board.
printTime :: Maze Tile -> Int
printTime m = sum [baseTime (getPoint m p) * positionFactor p | p <- allPoints m]

-- |
-- >>> part1 parsedExample
-- Part 1: 0
part1 :: Input -> IO ()
part1 input = do
  putStrLn "Part 1: "
  print input
  putStrLn "\n"
  let resolved = resolveAllKnowableTiles input
  print resolved
  print $ printTime resolved

getPoints :: Maze a -> [Point] -> [(Point, a)]
getPoints m ps = zip ps (map (getPoint m) ps)

setPoints :: Maze a -> [(Point, a)] -> Maze a
setPoints = foldl (\acc (p, v) -> setPoint acc p v)

-- Provides a list of "islands" of `.` points that still need to be resolved.
islands :: Maze Tile -> [Set Point]
islands m = connectedComponents $ buildGraphBidi points groundNeighbors
  where
    points = findPoints m (== Ground)
    groundNeighbors p = filter (\q -> getPoint m q == Ground) (neighbors4 m p)

-- Given a single "island" of `.` points will return all of the possible ways that the 
-- island can be resolved. Each list in the list of lists fully enumerates the states 
-- of every point in the island.
patches :: Maze Tile -> Set Point -> [[(Point, Tile)]]
patches m ps = go m allPts
  where
    allPts = toList ps
    go grid [] = [getPoints grid allPts]
    go grid (x : xs) = concatMap (\t -> go (setPoint grid x t) xs) (possibleTiles grid x)

-- The number of squares in the closed loop through start, or 0 if the trace
-- hits a damaged square or dead end before returning to start.
walkPath :: Maze Tile -> Point -> Int
walkPath m start = case getPoint m start of
  Hash -> error "hit # tile which shouldn't be possible"
  Ground -> 0
  _ -> case step m start of
    [first, _] -> go 1 start first
    _ -> 0
  where
    go len prev curr
      | curr == start = len
      | otherwise = case getPoint m curr of
          Hash -> error "hit # tile which shouldn't be possible"
          Ground -> 0
          _ -> case find (/= prev) (step m curr) of
            Just nextPoint -> go (len + 1) curr nextPoint
            Nothing -> 0

-- Checks to see if every tile
isFinished :: Maze Tile -> Bool
isFinished m = isAllPipes && isFullLoop
  where
    isAllPipes = null (findPoints m (== Ground))
    isFullLoop = length (findPoints m (/= Hash)) == walkPath m (0, 0)

-- Checks to see if a loop closes too early, without including every tile in the maze.
isEarlyClose :: Int -> Maze Tile -> Point -> Bool
isEarlyClose totalPipes m p = len > 0 && len < totalPipes
  where
    len = walkPath m p

-- Candidate boards from filling one island without closing an early loop.
validIslandMazes :: Int -> Maze Tile -> Set Point -> [Maze Tile]
validIslandMazes totalPipes m island =
  filter (\mm -> not (any (isEarlyClose totalPipes mm) (toList island))) mazes
  where
    mazes = map (setPoints m) (patches m island)

-- Fill every island that has only a single valid (non-early-closing) patch.
resolveForcedIslands :: Int -> Maze Tile -> Maze Tile
resolveForcedIslands totalPipes m = foldl tryIsland m (islands m)
  where
    tryIsland grid island = case validIslandMazes totalPipes grid island of
      [only] -> only
      _ -> grid

resolveUnknowns :: Maze Tile -> Maze Tile
resolveUnknowns m = fromMaybe (error "no solution found") (resolveUnknownsHelper totalPipes settled (islands settled))
  where
    totalPipes = length (findPoints m (/= Hash))
    settled = converge (resolveForcedIslands totalPipes) m
    resolveUnknownsHelper :: Int -> Maze Tile -> [Set Point] -> Maybe (Maze Tile)
    resolveUnknownsHelper _ grid [] = if isFinished grid then Just grid else Nothing
    resolveUnknownsHelper total grid (x : xs) = listToMaybe $ mapMaybe (\mm -> resolveUnknownsHelper total mm xs) (validIslandMazes total grid x)

-- |
-- >>> part2 parsedExample
-- Part 2: 0
part2 :: Input -> IO ()
part2 input = do
  putStr "Part 2: "
  let m = resolveAllKnowableTiles input
  let resolved = resolveUnknowns m
  print resolved
  print $ printTime resolved

solve :: FilePath -> IO ()
solve filePath = do
  contents <- readFile filePath
  case parse parseInput filePath contents of
    Left eb -> putStr (errorBundlePretty eb)
    Right input -> do
      part1 input
      part2 input
