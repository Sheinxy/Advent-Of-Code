# Chapter 11: The pi rabbit hole

## I'll have one pi please

Next stop: a warehouse where we can grab an official copy of pi.

Yes, pi, the number. How does one get an official copy of an irrational number with infinite digits? Beats me. Maybe it's just a single
page with the greek letter printed on it?

In any case, as always things aren't going smoothly: due to some rock related incident there are no computers available to get the location of pi.

Fortunately, there's still a backup copy of the logistics software, and I have a computer.

Unfortunately, this means that I am going to have to work on finding pi (no big deal!)

## Part one

The software is just a sequence of instructions that are either:
- acc = acc + x
- acc = X - acc

And an instruction can also have a condition of the form:
- if acc < Y
- if acc > Y

```
acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359
```

I've decided to reprensent that with the following types:
- An instruction is an operation and maybe a condition (which is just another operation)
- An operation is a left operand, an operation type and a right operand
- An operand is either a symbol (acc) or a number

```hs
data Operand = Symbol | Number Int deriving (Show, Eq, Ord)

data Operation = Operation {leftOperand :: Operand, operationType :: Char, rightOperand :: Operand} deriving (Show)

data Instruction = Instruction {instructionOperation :: Operation, instructionCondition :: Maybe Operation} deriving (Show)
```

I am using [parsec](https://hackage.haskell.org/package/parsec-3.1.18.0/docs/Text-Parsec.html) for the parsing:
It's basically just describing what a line might look like (acc = followed by an operation, followed maybe by if and another operation)

```hs
instruction :: Parser Instruction
instruction = Instruction <$> (string "acc = " *> operation) <*> optionMaybe (string " if " *> operation)

operation :: Parser Operation
operation = Operation <$> operand <*> (char ' ' *> anyChar <* char ' ') <*> operand

operand :: Parser Operand
operand = (Number <$> number) <|> (string "acc" $> Symbol)
  where
    number = read <$> ((++) <$> option "" (string "-") <*> many1 digit)

parseInstruction :: String -> Instruction
parseInstruction s = case parse instruction "" s of
  Left err    -> error (show err)
  Right instr -> instr
```

Technically speaking, this parser allows more than the puzzle tells us to handle. For example, it handles operations of the form `x + acc`. This is no big deal (I'm not going to handle these cases in the code anyway)

```hs
type Input = [Instruction]

type Output = Int

parseInput :: String -> Input
parseInput = map parseInstruction . lines
```

Now, running each operation with a starting value of 2026 is quite easy.

We can get the value of an operand based of whether it's a symbol (then it's the accumulator) or a number (its value).

```hs
getOperand :: Int -> Operand -> Int
getOperand acc Symbol   = acc
getOperand _ (Number x) = x
```

An operation and a condition can easily be translated into a Haskell function:
```hs
getOperation :: Char -> (Int -> Int -> Int)
getOperation '+' = (+)
getOperation '-' = (-)
getOperation _   = error "Not a supported operation"

getCondition :: Char -> (Int -> Int -> Bool)
getCondition '<' = (<)
getCondition '>' = (>)
getCondition _   = error "Not a conditional operator"
```

Checking if a condition is valid for an instruction is getting it's condition function and running it on the operands, or returning true when there are no conditions:

```hs
checkCondition :: Maybe Operation -> Int -> Bool
checkCondition Nothing _ = True
checkCondition (Just (Operation l o r)) acc = getCondition o (getOperand acc l) (getOperand acc r)
```

Computing an instruction is doing nothing when the condition is false, otherwise running its operations on the operands:
```hs
computeInstruction :: Int -> Instruction -> Int
computeInstruction acc (Instruction op cond)
  | not (checkCondition cond acc) = acc
  | otherwise = getOperation (operationType op) (getOperand acc (leftOperand op)) (getOperand acc (rightOperand op))
```

And the whole thing is computing each instruction with an accumulator starting at 2026:
```hs
partOne :: Input -> Output
partOne = foldl computeInstruction 2026
```

Easy!

## Part two

Alrighty so... The software works the other way: it doesn't give a location ID from an item number. It gives an item number from a location ID.

So... We need to find the location IDs that yield 2026...

Oh gosh.

Well, it's not actually that hard actually! We can go in reverse and compute the [preimage](https://en.wikipedia.org/wiki/Image_(mathematics)) for each instruction.

We only have two types of operations:
- acc' = acc + x, which has a preimage of acc = acc' - x
- acc' = x - acc, which has a preimage of acc = x - acc'

```hs
computePreimage :: Operation -> Int -> Int
computePreimage (Operation Symbol '+' (Number x)) acc = acc - x
computePreimage (Operation (Number x) '-' Symbol) acc = x - acc
computePreimage _ _ = error "Invalid operation"
```

Now, finding the preimage is easy:
- If an instruction has no condition, it's just computing the preimage of its operation
- If an instruction has a condition:
  - If the current image doesn't match the condition, then it is a valid preimage (e.g: acc' = acc + 1 if acc < 1, then if acc = 1 acc' is also 1. There's an implicit "else acc' = acc)
  - If the preimage that is computed from the operation matches the condition, it is a valid preimage.

We can start by computing the preimage of 2026 for the last instruction, and go upwards the list.

```hs
computePreimages :: Set Int -> [Instruction] -> Set Int
computePreimages acc [] = acc
computePreimages acc ((Instruction op Nothing) : ls) = computePreimages acc' ls
  where
    acc' = Set.map (computePreimage op) acc
computePreimages acc ((Instruction op cond) : ls) = computePreimages acc' ls
  where
    skipping = Set.filter (not . checkCondition cond) acc
    taking = Set.filter (checkCondition cond) $ Set.map (computePreimage op) acc
    acc' = skipping `union` taking
    
partTwo :: Input -> Output
partTwo = size . computePreimages (singleton 2026) . reverse
```

Now this works.

The problem is that our input had a **lot** of preimages. And computing them all is slow.

A nice thing about our input though (and I'm pretty sure it is specific today's inputs, so this isn't really a general solution to this problem _which is sad_), is
that the preimages tend to cluster in continuous ranges.

The example input shows that well:

```
412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447,
448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477,
478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507
```

Notice how we have 40 numbers but a lot of them follow each other?

Well, we can use that to speed up computations: all of our operations are [linear functions](https://en.wikipedia.org/wiki/Linear_function).
So if we have a range (a, b), then the bounds of applying this function to every number in that range is going to be (f(a), f(b)) (or the other way if f is decreasing, but you get the idea).

Now, I'm simply going to represent a range as an ordered tuple of Ints.

```hs
makeRange :: (Int, Int) -> (Int, Int)
makeRange (x, y) = if y < x then (y, x) else (x, y)
```

The case where the is no condition is quite simple: we just apply our computePreimage to both ends of the range:
```hs
computePreimages :: [(Int, Int)] -> [Instruction] -> [(Int, Int)]
computePreimages ranges [] = ranges
computePreimages ranges ((Instruction op cond) : ls) = case cond of
  Nothing -> let ranges' = map (makeRange . both (computePreimage op)) ranges in computePreimages ranges' ls
```

If there is one condition, then we need to look at two different things:
- We can keep the subrange in an interval that still matches the condition after a transformation
- We can keep the subrange in an interval that doesn't match the condition.

For example, if we're looking at the interval (0, 2), and the operation is acc = acc + -1 if acc < 2, then:
  - The preimage of acc = acc + -1 is (1, 3), however the condition acc < 2 means that only the subrange (1, 1) is valid for that
  - If acc is 2 then acc = acc + -1 if acc < 2 is also 2, therefore 2 is a valid preimage, so the subrange (2, 2) is valid

I start by making helper functions to get a subrange that is either above or below a given number:
```hs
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
```

Then, I also have a function to fuze a list of ranges together, so that if we have [(0, 1), (2, 3)] we can work with a single range [(0, 3)]

```hs
fuzeRanges :: [(Int, Int)] -> [(Int, Int)]
fuzeRanges =
  map (\l -> (minimum . map fst $ l, maximum . map snd $ l))
    . connectBy (\(a, b) (c, _) -> c `isInRange` (a, b + 1))
    . sort
```

It works by sorting the ranges, so that they're ordered by lowest bound, then it groups ranges together one the lowest bound of the second range overlaps with the first range. When all the ranges are properly connected together, we get the new bounds by finding the minimum lowest bound and the maximum highest bound.

With that we have all that we need to compute the preimages:
- If there is no condition, it's just computing the preimages of the bounds of each range
- If there is a condition, it's taking the valid subranges for the possible preimages (either preimage that is computed, or preimage because of a non-matching condition)

```hs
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
```

## Epilogue

One more day! This is almost over!
