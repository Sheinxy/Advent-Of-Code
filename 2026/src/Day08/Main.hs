module Day08.Main (day08) where

import           AOC                     (submit)
import           Data.List.Split         (splitOn)
import           Math.NumberTheory.Roots (integerSquareRoot)
import           Safe                    (findJust)

type Input = (String, Int, Int)

type Output = String

parseInput :: String -> Input
parseInput s = (seed, read start, read len)
  where
    [seed, start, len] = map ((!! 1) . splitOn ": ") $ lines s

partOne :: Input -> Output
partOne (seed, start, len) = take len . drop (start - 1) . findJust isLongEnough $ steps
  where
    step p n = p ++ reverse (take n $ drop (n - 1) p)
    steps = scanl step seed [1 ..]
    isLongEnough = (>= start + len) . length

lengthAfter :: Integer -> Integer -> Integer
lengthAfter l n = l + (n * (n + 1)) `div` 2

getNeededSteps :: Integer -> Integer -> Integer
getNeededSteps l k = findJust ((>= k) . lengthAfter l) [n ..] -- Adjusting for flooring
  where
    n = (integerSquareRoot (1 + 8 * (k - l)) - 1) `div` 2

partTwo :: Input -> Output
partTwo (seed, start, len) = [getCharAt n | n <- [start' .. start' + fromIntegral len - 1]]
  where
    l = fromIntegral (length seed) :: Integer
    start' = 100000000000000 + fromIntegral start :: Integer
    getCharAt n
      | n <= l = seed !! (fromInteger n - 1)
      | otherwise = getCharAt n'
      where
        needed = getNeededSteps l n
        n' = needed + (lengthAfter l needed - n)

day08 :: String -> String -> IO ()
day08 "parse" = print . parseInput
day08 "one"   = print . partOne . parseInput
day08 "two"   = print . partTwo . parseInput
day08 "sone"  = submit 2026 8 1 . partOne . parseInput
day08 "stwo"  = submit 2026 8 2 . partTwo . parseInput
day08 _       = error "Undefined part"
