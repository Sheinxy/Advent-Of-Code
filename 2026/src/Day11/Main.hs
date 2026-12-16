module Day11.Main (day11) where

import           AOC              (submit)
import           AOC.Utils
import           Data.List
import           Data.Maybe
import           Data.Tuple.Extra (both)
import           Day11.Parser

type Input = [Instruction]

type Output = Int

parseInput :: String -> Input
parseInput = map parseInstruction . lines

getOperand :: Int -> Operand -> Int
getOperand acc Symbol   = acc
getOperand _ (Number x) = x

getOperation :: Char -> (Int -> Int -> Int)
getOperation '+' = (+)
getOperation '-' = (-)
getOperation _   = error "Not a supported operation"

getCondition :: Char -> (Int -> Int -> Bool)
getCondition '<' = (<)
getCondition '>' = (>)
getCondition _   = error "Not a conditional operator"

checkCondition :: Maybe Operation -> Int -> Bool
checkCondition Nothing _ = True
checkCondition (Just (Operation l o r)) acc = getCondition o (getOperand acc l) (getOperand acc r)

computeInstruction :: Int -> Instruction -> Int
computeInstruction acc (Instruction op cond)
  | not (checkCondition cond acc) = acc
  | otherwise = getOperation (operationType op) (getOperand acc (leftOperand op)) (getOperand acc (rightOperand op))

partOne :: Input -> Output
partOne = foldl computeInstruction 2026

computePreimage :: Operation -> Int -> Int
computePreimage (Operation Symbol '+' (Number x)) acc = acc - x
computePreimage (Operation (Number x) '-' Symbol) acc = x - acc
computePreimage _ _ = error "Invalid operation"

makeRange :: (Int, Int) -> (Int, Int)
makeRange (x, y) = if y < x then (y, x) else (x, y)

getRangeAbove :: Int -> (Int, Int) -> Maybe (Int, Int)
getRangeAbove n r@(x, y)
  | n >= y = Nothing
  | n < x = Just r
  | otherwise = Just (n + 1, y)

getRangeBelow :: Int -> (Int, Int) -> Maybe (Int, Int)
getRangeBelow n r@(x, y)
  | n <= x = Nothing
  | n <= y = Just (x, n - 1)
  | otherwise = Just r

fuzeRanges :: [(Int, Int)] -> [(Int, Int)]
fuzeRanges =
  map (\l -> (minimum . map fst $ l, maximum . map snd $ l))
    . connectBy (\(a, b) (c, _) -> c `isInRange` (a, b + 1))
    . sort

computePreimages :: [(Int, Int)] -> [Instruction] -> [(Int, Int)]
computePreimages ranges [] = ranges
computePreimages ranges ((Instruction op cond) : ls) = case cond of
  Nothing -> let ranges' = map (makeRange . both (computePreimage op)) ranges in computePreimages ranges' ls
  Just (Operation Symbol '<' (Number n)) ->
    let transformedRanges = map (makeRange . both (computePreimage op)) ranges
        belowRanges = mapMaybe (getRangeBelow n) transformedRanges
        aboveRanges = mapMaybe (getRangeAbove (n - 1)) ranges
        ranges' = fuzeRanges $ aboveRanges ++ belowRanges
     in computePreimages ranges' ls
  Just (Operation Symbol '>' (Number n)) ->
    let transformedRanges = map (makeRange . both (computePreimage op)) ranges
        aboveRanges = mapMaybe (getRangeAbove n) transformedRanges
        belowRanges = mapMaybe (getRangeBelow (n + 1)) ranges
        ranges' = fuzeRanges $ aboveRanges ++ belowRanges
     in computePreimages ranges' ls
  _ -> error "Invalid instruction"

partTwo :: Input -> Output
partTwo = sum . map (\(x, y) -> y - x + 1) . computePreimages [(2026, 2026)] . reverse

day11 :: String -> String -> IO ()
day11 "parse" = print . parseInput
day11 "one"   = print . partOne . parseInput
day11 "two"   = print . partTwo . parseInput
day11 "sone"  = submit 2026 11 1 . show . partOne . parseInput
day11 "stwo"  = submit 2026 11 2 . show . partTwo . parseInput
day11 _       = error "Undefined part"
