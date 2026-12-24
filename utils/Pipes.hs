module Pipes
  ( Tile (..),
    parseTile,
    goesToDirs,
    acceptsFromDirs,
    isAllowed,
    step,
  )
where

import Maze
import Parsers (Parser)
import Text.Megaparsec (choice)
import Text.Megaparsec.Char (char)

-- | One square of a pipe grid. The corner pieces are named after the two
--   directions they join: 'NE' is the letter L, which joins north and east.
data Tile = Start | Vertical | Horizontal | Ground | NE | NW | SW | SE | Hash deriving (Eq)

instance Show Tile where
  show Start = "S"
  show Vertical = "|"
  show Horizontal = "-"
  show Ground = "."
  show NE = "L"
  show NW = "J"
  show SW = "7"
  show SE = "F"
  show Hash = "#"

-- | Parse one square from its character.
parseTile :: Parser Tile
parseTile =
  choice
    [ Start <$ char 'S',
      Vertical <$ char '|',
      Horizontal <$ char '-',
      Ground <$ char '.',
      NE <$ char 'L',
      NW <$ char 'J',
      SW <$ char '7',
      SE <$ char 'F',
      Hash <$ char '#'
    ]

-- | The directions a pipe leads out in. 'Ground' and 'Hash' lead nowhere.
goesToDirs :: Tile -> [Direction]
goesToDirs Vertical = [North, South]
goesToDirs Horizontal = [East, West]
goesToDirs NE = [North, East]
goesToDirs NW = [North, West]
goesToDirs SW = [South, West]
goesToDirs SE = [South, East]
goesToDirs Ground = []
goesToDirs Hash = []
goesToDirs t = error $ "dirsAllowed: Unsupported tile=" ++ show t

-- | The directions of travel a pipe can be entered with: moving north into
--   a 7 works, because a 7 is open at the bottom.
acceptsFromDirs :: Tile -> [Direction]
acceptsFromDirs Vertical = [North, South]
acceptsFromDirs Horizontal = [East, West]
acceptsFromDirs NE = [South, West]
acceptsFromDirs NW = [South, East]
acceptsFromDirs SW = [North, East]
acceptsFromDirs SE = [North, West]
acceptsFromDirs Ground = [North, South, East, West]
acceptsFromDirs Hash = []
acceptsFromDirs t = error $ "acceptsFrom: Unsupported tile=" ++ show t

-- | Whether the pipe at a point connects to the pipe next to it in the
--   given direction.
isAllowed :: Maze Tile -> Point -> Direction -> Bool
isAllowed b p d = inBounds b newPoint && d `elem` goesToDirs oldTile && d `elem` acceptsFromDirs newTile
  where
    oldTile = getPoint b p
    newPoint = movePoint p d
    newTile = getPoint b newPoint

-- | The neighbouring points that the pipe at a point connects to.
step :: Maze Tile -> Point -> [Point]
step b p =
  let allowedDirs = filter (isAllowed b p) [North, East, South, West]
   in map (movePoint p) allowedDirs
