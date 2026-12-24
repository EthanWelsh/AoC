{-# OPTIONS_GHC -Wno-orphans #-}
module Year2026.Day07 (solve) where

import Parsers (Parser)
import Text.Megaparsec (choice, eof, errorBundlePretty, parse, sepEndBy1, some)
import Text.Megaparsec.Char (char, eol, string, upperChar)
import qualified Text.Megaparsec.Char.Lexer as L
import Matrix (Point)
import Data.Foldable (asum)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Ratio (denominator, numerator)
import qualified Data.Set as Set

-- A is at 10606,13707
-- B is +17,-161 from A
-- C is -91,+60 from D
-- E is at 10379,13888
-- G is +0,-0 from H
-- SHOVEL is between F and C
-- F is at 9960,13817
-- D is between E and B

data Instruction = Absolute String Point | Relative String Point String | Between String String String
  deriving (Show, Eq)

type Input = Map.Map String [Instruction]

-- Lets points be combined with + and -, one coordinate at a time.
instance (Num a, Num b) => Num (a, b) where
  (x, y) + (x', y') = (x + x', y + y')
  (x, y) - (x', y') = (x - x', y - y')
  (x, y) * (x', y') = (x * x', y * y')
  abs (x, y) = (abs x, abs y)
  signum (x, y) = (signum x, signum y)
  fromInteger n = (fromInteger n, fromInteger n)

-- A name such as A or SHOVEL.
nameP :: Parser String
nameP = some upperChar

-- Two numbers with a comma between them, such as 10606,13707 or +17,-161.
pointP :: Parser Int -> Parser Point
pointP numberP = (,) <$> numberP <* char ',' <*> numberP

-- One line. Every line starts with a name and " is "; the next word or sign
-- says which kind of instruction it is, so no alternative needs try.
instructionP :: Parser Instruction
instructionP = do
  name <- nameP <* string " is "
  choice
    [ Absolute name <$> (string "at " *> pointP L.decimal),
      Between name <$> (string "between " *> nameP) <* string " and " <*> nameP,
      Relative name <$> pointP (L.signed (pure ()) L.decimal) <* string " from " <*> nameP
    ]

nameOf :: Instruction -> String
nameOf (Absolute name _) = name
nameOf (Relative name _ _) = name
nameOf (Between name _ _) = name

-- A "from" line read the other way round: if A is +1,+1 from B, then B is
-- -1,-1 from A.
reversed :: Instruction -> [Instruction]
reversed (Relative name delta other) = [Relative other (negate delta) name]
reversed _ = []

-- The instructions for each name, in file order, followed by the reversed
-- "from" lines that mention it.
byName :: [Instruction] -> Map.Map String [Instruction]
byName instructions = Map.fromListWith (flip (++)) [(nameOf i, [i]) | i <- instructions ++ concatMap reversed instructions]

parseInput :: Parser Input
parseInput = byName <$> instructionP `sepEndBy1` eol <* eof

-- The point halfway between two points.
between :: Point -> Point -> Point
between (ra, ca) (rb, cb) = ((ra + rb) `div` 2, (ca + cb) `div` 2)

-- The position of a name, from the first of its instructions that leads to
-- one. Nothing if none of them does, or if the name has no instructions.
-- The set holds the names already being worked out, so that two names defined
-- from each other do not send it round in a circle.
resolve :: Input -> String -> Maybe Point
resolve input = go Set.empty
  where
    go seen x
      | x `Set.member` seen = Nothing
      | otherwise = asum (map follow (Map.findWithDefault [] x input))
      where
        next = go (Set.insert x seen)
        follow (Absolute _ p) = Just p
        follow (Relative _ delta other) = (+ delta) <$> next other
        follow (Between _ a b) = between <$> next a <*> next b

-- So much of each name; the plain number is filed under the empty name "".
type Expr = Map String Rational

-- Swaps one name in an expression for its description.
replace :: String -> Expr -> Expr -> Expr
replace name description e = case Map.lookup name e of
  Nothing -> e
  Just k -> Map.filter (/= 0) (Map.unionWith (+) (Map.delete name e) (Map.map (* k) description))

-- One coordinate of an instruction, as an expression that must come to zero:
-- "M is between A and B" says 2 M - A - B = 0.
mustBeZero :: (Point -> Int) -> Instruction -> Expr
mustBeZero c i = Map.filter (/= 0) . Map.fromListWith (+) $ case i of
  Absolute name p -> [(name, 1), ("", -fromIntegral (c p))]
  Relative name d other -> [(name, 1), (other, -1), ("", -fromIntegral (c d))]
  Between name a b -> [(name, 2), (a, -1), (b, -1)]

-- Takes in one more instruction. The map describes some names in terms of
-- names that have no description yet. The instruction is rewritten with
-- those descriptions; if a name is left in it, it becomes that name's
-- description, and every older description that used the name is rewritten.
learn :: Map String Expr -> Expr -> Map String Expr
learn known e0 = case Map.lookupMin (Map.delete "" e) of
  Nothing -> known
  Just (name, k) -> Map.insert name description (Map.map (replace name description) known)
    where description = Map.map (/ negate k) (Map.delete name e)
  where
    e = Map.foldrWithKey replace e0 known

-- One coordinate of every name whose description has come down to a number.
coordinate :: (Point -> Int) -> Input -> Map String Rational
coordinate c input = Map.map (Map.findWithDefault 0 "") (Map.filter (Map.null . Map.delete "") descriptions)
  where
    descriptions = foldl learn Map.empty (map (mustBeZero c) (concat (Map.elems input)))

-- The position of a name, when the instructions pin it down to whole numbers.
locate :: Input -> String -> Maybe Point
locate input name = (,) <$> whole fst <*> whole snd
  where
    whole c = case Map.lookup name (coordinate c input) of
      Just v | denominator v == 1 -> Just (fromInteger (numerator v))
      _ -> Nothing

-- |
-- >>> part1 parsedExample
-- Part 1: 0
part1 :: Input -> IO ()
part1 input = do
  putStr "Part 1: "
  --print input
  print $ resolve input "SHOVEL"

-- |
-- >>> part2 parsedExample
-- Part 2: 0
part2 :: Input -> IO ()
part2 input = do
  putStr "Part 2: "
  print $ locate input "X"

solve :: FilePath -> IO ()
solve filePath = do
  contents <- readFile filePath
  case parse parseInput filePath contents of
    Left eb -> putStr (errorBundlePretty eb)
    Right input -> do
      part1 input
      part2 input
