module Year2026.Day05 (solve) where

import Control.Monad (void)
import Data.List (nub)
import Numeric (showOct)
import Parsers (Parser)
import Text.Megaparsec (parse, errorBundlePretty, sepBy, try, (<|>))
import Text.Megaparsec.Char (char, string)
import qualified Text.Megaparsec.Char.Lexer as L
import Data.HashSet (HashSet)
import qualified Data.HashSet as HashSet
import Data.Set (Set)
import qualified Data.Set as Set

data Button = Number Int | Multiply Int | Divide Int | Replace Int Int | Octal | Backspace deriving (Show, Eq)
type Input = [Button]

buttonParser :: Parser Button -> Parser Button
buttonParser p = do
  void $ char '['
  b <- p
  void $ char ']'
  return b

parseNumber :: Parser Button
parseNumber = buttonParser $ do
  Number <$> L.decimal

parseMultiply :: Parser Button
parseMultiply = buttonParser $ do
  void $ char '*'
  Multiply <$> L.decimal

parseDivide :: Parser Button
parseDivide = buttonParser $ do
  void $ char '/'
  Divide <$> L.decimal

parseReplace :: Parser Button
parseReplace = buttonParser $ do
  from <- L.decimal
  void $ string "->"
  Replace from <$> L.decimal

parseOctal :: Parser Button
parseOctal = buttonParser $ do
  void $ string "oct"
  return Octal

parseBackspace :: Parser Button
parseBackspace = buttonParser $ do
  void $ string "bksp"
  return Backspace


-- [*9] [0->3] [/3] [*5] [5] [oct] [1->9] [9] [bksp]
-- [9] [*9] [/2] [1->9] [oct] [bksp]
parseInput :: Parser Input
parseInput = (try parseNumber <|> try parseMultiply <|> try parseDivide <|> try parseReplace <|> try parseOctal <|> parseBackspace) `sepBy` (char ' ')

replace :: Eq a => [a] -> a -> a -> [a]
replace xs x y = map (\z -> if z == x then y else z) xs

step :: Int -> Button -> Int
step 0 (Number x) = x
step n (Number x) = read (show n ++ show x)
step n (Multiply x) = n * x
step n (Divide x) = n `div` x
step n (Replace from to) = read $ replace (show n) (head (show from)) (head (show to))
step n Octal = read (showOct n "")
step n Backspace = n `div` 10

takeSteps :: Input -> Int -> Int -> [Int]
takeSteps _ 0 _ = [0]
takeSteps buttons n display =  do
  button <- buttons
  let newValue = step display button
  newValue : takeSteps buttons (n - 1) newValue

-- |
-- >>> part1 parsedExample
-- Part 1: 0
part1 :: Input -> IO ()
part1 input = do
  putStr "Part 1: "
  print $ sum $ nub $ takeSteps input 3 0

-- A press that would show more than four digits does nothing.
stepCapped :: Button -> Int -> Int
stepCapped button n
  | next > 9999 = n
  | otherwise = next
  where
    next = step n button

-- Every value reachable from the start, including the start itself.
reachable :: Ord a => (a -> [a]) -> a -> Set a
reachable neighbors start = go (Set.singleton start) [start]
  where
    go seen [] = seen
    go seen (x : queue) = go (foldr Set.insert seen new) (queue ++ new)
      where
        new = filter (`Set.notMember` seen) (neighbors x)

-- |
-- >>> part2 parsedExample
-- Part 2: 0
part2 :: Input -> IO ()
part2 input = do
  putStr "Part 2: "
  print $ sum $ reachable (\display -> map (`stepCapped` display) input) 0

solve :: FilePath -> IO ()
solve filePath = do
  contents <- readFile filePath
  case parse parseInput filePath contents of
    Left eb -> putStr (errorBundlePretty eb)
    Right input -> do
      part1 input
      part2 input
