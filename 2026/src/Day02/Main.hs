module Day02.Main (day02) where

import           AOC       (submit)
import           Data.List (sortBy)
import           Data.Ord
import           Safe      (elemIndexJust)

type Input = [Int]

type Output = Int

parseInput :: String -> Input
parseInput = map (`elemIndexJust` "oygbvr")

partOne :: Input -> Output
partOne input = sum . map (\(s, e) -> (e - s - 1) `mod` 6 + 1) $ travels
  where
    travels = zip (5 : input) input

partTwo :: Input -> Output
partTwo = partOne . sortBy (comparing Down)

day02 :: String -> String -> IO ()
day02 "parse" = print . parseInput
day02 "one"   = print . partOne . parseInput
day02 "two"   = print . partTwo . parseInput
day02 "sone"  = submit 2026 2 1 . show . partOne . parseInput
day02 "stwo"  = submit 2026 2 2 . show . partTwo . parseInput
day02 _       = error "Undefined part"
