{- HLINT ignore "Use Down" -}
module Year2026.Day01 (solve) where

import Data.List (nub, sortBy)
import Parsers (Parser)
import Text.Megaparsec (eof, errorBundlePretty, parse, sepEndBy1)
import Text.Megaparsec.Char (eol)
import qualified Text.Megaparsec.Char.Lexer as L
import Data.Ord (comparing)

-- $setup
-- >>> import Text.Megaparsec (parse)
-- >>> import System.IO.Unsafe (unsafePerformIO)
-- >>> let example = unsafePerformIO $ readFile "years/Year2026/input/sample/Day01.txt"
-- >>> let Right parsedExample = parse parseInput "" example

type Input = [Int]

parseInput :: Parser Input
parseInput = L.decimal `sepEndBy1` eol <* eof

countOccurences :: Eq a => [a] -> [(a, Int)]
countOccurences xs = [(x, length $ filter (== x) xs) | x <- nub xs]

-- 186276
part1 :: Input -> IO ()
part1 input = do
  putStr "Part 1: "
  print $ product $ map fst $ take 3 $ sortBy (flip (comparing snd)) (countOccurences input)

part2 :: Input -> IO ()
part2 input = do
  putStr "Part 2: "
  print $ product $ map fst $ take 3 $ sortBy (comparing snd) (countOccurences input)

solve :: FilePath -> IO ()
solve filePath = do
  contents <- readFile filePath
  case parse parseInput filePath contents of
    Left eb -> putStr (errorBundlePretty eb)
    Right input -> do
      part1 input
      part2 input
