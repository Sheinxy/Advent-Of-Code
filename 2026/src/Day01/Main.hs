module Day01.Main (day01) where

import           AOC       (submit)
import           AOC.Utils (count)
import           Data.List (sortBy)
import           Data.Ord

type Input = [Int]

type Output = Int

parseInput :: String -> Input
parseInput = map read . lines

partOne :: Input -> Output
partOne = product . map fst . take 3 . sortBy (comparing (Down . snd)) . count

partTwo :: Input -> Output
partTwo = product . map fst . take 3 . sortBy (comparing snd) . count

day01 :: String -> String -> IO ()
day01 "parse" = print . parseInput
day01 "one"   = print . partOne . parseInput
day01 "two"   = print . partTwo . parseInput
day01 "sone"  = submit 2026 1 1 . show . partOne . parseInput
day01 "stwo"  = submit 2026 1 2 . show . partTwo . parseInput
day01 _       = error "Undefined part"
