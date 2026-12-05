module Day04.Main (day04) where

import           AOC       (submit)
import           Data.List (inits)
import           Safe      (findJust)

type Input = [String]

type Output = Int

parseInput :: String -> Input
parseInput = lines

isValidPrefix :: String -> String -> Bool
isValidPrefix "" _ = True
isValidPrefix xs prefix =
  and (zipWith isValidPair prefix xs)
    && isValidPrefix (drop prefixLen xs) (zipWith fixValue prefix xs)
  where
    prefixLen = length prefix
    fixValue a b = case a of '?' -> b; _ -> a
    isValidPair a b = a == '?' || b == '?' || a == b

findSmallestPrefix :: String -> String
findSmallestPrefix barcode = findJust (isValidPrefix barcode) prefixes
  where
    prefixes = tail $ inits barcode

partOne :: Input -> Output
partOne = sum . map (length . findSmallestPrefix)

partTwo :: Input -> Output
partTwo = length . findSmallestPrefix . concat

day04 :: String -> String -> IO ()
day04 "parse" = print . parseInput
day04 "one"   = print . partOne . parseInput
day04 "two"   = print . partTwo . parseInput
day04 "sone"  = submit 2026 4 1 . show . partOne . parseInput
day04 "stwo"  = submit 2026 4 2 . show . partTwo . parseInput
day04 _       = error "Undefined part"
