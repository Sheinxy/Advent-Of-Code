# Chapter 08: Wordpasswordpasswordpass

## My password is 4

That the neutrino collector facility needs a password to be accessed, I can understand.

That no elf thought of bringing a password generator beforehand, I can't.

But it's no problem for me and my Haskell skills! I bet this won't take long

__As a wise man once said: watch me do a naive implementation at 1AM for part one before part two is like "same thing but x10^10" (I was that wise man)__

# Part one

The input is pretty simple: we have a starting seed, a length before the password starts, and the password length:

```
Seed: abcde
Password start: 60
Password length: 8
```

Unlike yesterday where I thought using Parsec was a nice idea, I went for a very simple approach here.

I just split each lines by ": ", and I convert lines 2 and 3 into Ints:

```hs
type Input = (String, Int, Int)

type Output = String

parseInput :: String -> Input
parseInput s = (seed, read start, read len)
  where
    [seed, start, len] = map ((!! 1) . splitOn ": ") $ lines s
```

Now, to get the password we can just follow the algorithm:
- For step N, start at character N and take the N next characters. Reverse everything, and append it at the end of the buffer.

```hs
partOne :: Input -> Output
partOne (seed, start, len) = take len . drop (start - 1) . findJust isLongEnough $ steps
  where
    step p n = p ++ reverse (take n $ drop (n - 1) p)
    steps = scanl step seed [1 ..]
    isLongEnough = (>= start + len) . length
```

Is it naive? Yes. Is it simple? Yes. Does it work? Yes.

## Part two

And now, the starting position for the password is deferred by 100000000000000.

Oh no...


Well, we don't actually need to compute the whole string to get the character at position K.

The idea is quite simple:

For a given step N, the N characters that we append come from the characters at positions N to 2N - 1 (reversed) in the string.

Now, from a position, how do we know which step this position comes from? The answer is: high school maths.

The total length of the buffer is just length seed + 1 + 2 + 3 ... + N, which is length seed + N(N+1)/2.

To get a buffer of length at least k (so to find the step at which this position appears), we can just solve a quadratic equation:

N >= (sqrt(1 + 8(k - length seed)) - 1) / 2

Because we're dealing with really huge numbers here, I'm using the Integer type. I'm using the [integer-roots](https://hackage-content.haskell.org/package/integer-roots-1.0.4.0/docs/Math-NumberTheory-Roots.html#v:integerSquareRoot) library for fast, reliable square roots on Integers.

The downside of working with integers here is that flooring might not give me the result I want (I might get a result below what we want), so I'm using that result as a lower bound for N and I find the first one that gives a buffer of length at least k.

```hs
lengthAfter :: Integer -> Integer -> Integer
lengthAfter l n = l + (n * (n + 1)) `div` 2

getNeededSteps :: Integer -> Integer -> Integer
getNeededSteps l k = findJust ((>= k) . lengthAfter l) [n ..] -- Adjusting for flooring
  where
    n = (integerSquareRoot (1 + 8 * (k - l)) - 1) `div` 2
```

Now, finding the character at a position k is simple:
- If k is less than or equal to the length of the seed, it's just the character inside the seed
- Find the step N at which this position appears
- This character k is the same as the character in position N + (length of buffer at N - N)

```hs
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
```

Yeah, I'm using a 1-index here everywhere. It was just a bit less confusing for me when working with the puzzle's statements.

## Epilogue

Two thirds of the way there! I have a feeling christmas will be saved this year once again :)
