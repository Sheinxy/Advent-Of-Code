# Chapter 07: A volcano, lava, and a shovel

## Did somebody say a volcano?

There is nothing that screams more "north pole" than a volcano.

This stop should be a short one: grab a shovel, dig some barrel, profit.

Well, it would be if somebody didn't forget to bring a shovel... Thanksfully, we have instructions
to find the emergency shovel

Unfortunately, it is not as simple as just "the shovel is here" :)

## Part one

The input is a list of instructions, each describing some location in one of three ways:
- Absolute coordinates
- Relative coordinates
- Middle point of two other locations

```
A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
```

I represent that with a data type, and I parse everything using [parsec](https://wiki.haskell.org/Parsec):

```hs
data Position = Absolute (Int, Int) | Relative (Int, Int) String | Between String String deriving (Eq, Show, Ord)

position :: Parser (String, Position)
position =
  (,)
    <$> many letter
    <*> ( string " is "
            *> (absolute <|> between <|> relative)
        )

absolute :: Parser Position
absolute = do
  _ <- string "at "
  x <- read <$> many1 digit <* char ','
  y <- read <$> many1 digit
  return (Absolute (x, y))

between :: Parser Position
between =
  string "between "
    >> Between
      <$> many letter
      <* string " and "
      <*> many letter

relative :: Parser Position
relative =
  Relative
    <$> ((,) <$> relativeNumber <*> relativeNumber)
    <*> (string "from " *> many letter)
  where
    relativeNumber = read <$> (optional (char '+') *> manyTill anyChar (oneOf ", "))
```

I am not going to go into much details for this parser ode. It's basically just describing the different part of each type of instruction (and, as much as I love writing parsers, this one isn't my best + I'm a bit tired and way behind the schedules so I don't have that much time, sorry :c)

Now, one funny thing I realised, that is of no impact for this first part, is that one location might
be described by multiple instructions. So, I map each location to a list of position:

```hs
type Input = Map String [Position]

type Output = String

parseInput :: String -> Input
parseInput = fromList . groupSort . map parsePosition . lines
```

Now, when trying to get the coordinates of a location, I try every position and stop at the first one that can give me its coordinates.

Getting the coordinates is simple, we only have three cases:
- If it's an absolute position, then we return that position
- If it's a relative, we first get the coordinates of the point that is relative to the location we're looking for, and we shift its coordinates by the defined amount
- If it's a middle point, we get the coordinates of the first two points and we get its middle point.

Because I'm paranoid, I memoized this process (in case some location might be computed multiple times), and I put everything inside the Maybe monad so that if an instruction yields nothing we can know it (I mainly did this because I noticed that I had multiple instructions for one location, and not all of them were computable like that, but part two showed me it was basically expected and that I was probably just able to avoid that.)

```hs
getCoordinates :: Input -> String -> Maybe (Int, Int)
getCoordinates instructions = memoFix go
  where
    go f l = case Data.Map.lookup l instructions of
      Nothing -> Nothing
      Just ps -> firstJusts $ map get ps
      where
        get (Absolute p) = Just p
        get (Relative (dx, dy) l') = f l' <&> bimap (dx +) (dy +)
        get (Between l1 l2) = do
          (x1, y1) <- f l1
          (x2, y2) <- f l2
          return ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

partOne :: Input -> Output
partOne instructions = case getCoordinates instructions "SHOVEL" of
  Nothing     -> error "SHOVEL not found or dependent on an unknown label"
  Just (x, y) -> show x ++ "," ++ show y
```

## Part two

Now that we have our shovel, we can start digging under the x.

The X which is... somewhere uncomputable! (see, I told you returning `Nothing` was the right call!)

In fact, here is what our input looks like:

![Graph of the input](https://media.githubusercontent.com/media/Sheinxy/Advent-Of-Code/refs/heads/main/2026/writeups/Day07/input.png)

We have a nice simple graph where the shovel was.

And we have an horrible, uncomputable graph where the X is.

I say uncomputable, because we can't apply the same algorithm than part 1. For example, let's take the following:

```
A is at (1, 2)
B is at (1, 5)
B is between A and C
```

We can technically compute C, but it's a bit more complicated than what we were previously doing.

Now, multiply this complexity by hundreds of nodes: that's a bit annoying (not impossible, but a bit annoying) to generalize.

Thanksfully, what we have is just a bunch of constraints, meaning we can use a solver such as [SBV](https://hackage.haskell.org/package/sbv)!

The idea is pretty simple, we define a bunch of symbols that we want to solve for: xLOCATION and yLOCATION for every location in our instruction, even if they're not what the instruction defines (some locations don't have a defining instruction, they're just dependencies of another instruction. It's the case for 'X')

Once we have the symbols, we add a constraint for every instruction:
- A is at (1, 2) means that xA = 1 and yA = 2
- A is (-1, -2) from B means that xA = xB - 1 and yA = yB - 2
- A is between B and C means that 2 \* xA = xB + xC and 2 \* yA = yB + yC

```hs
satSolve :: [String] -> [(String, [Position])] -> IO SatResult
satSolve nodes constrains = sat $ do
  xs <- sReals (map ('x' :) nodes)
  ys <- sReals (map ('y' :) nodes)

  let xMap = fromList $ zip nodes xs
  let yMap = fromList $ zip nodes ys
  for_ constrains $ \(k, cs) -> do
    let xk = fromJust $ Map.lookup k xMap
    let yk = fromJust $ Map.lookup k yMap
    for_ cs $ \case
      Absolute (x, y) -> do
        constrain $ xk .== fromIntegral x
        constrain $ yk .== fromIntegral y
      Relative (dx, dy) n -> do
        let xn = fromJust $ Map.lookup n xMap
        let yn = fromJust $ Map.lookup n yMap
        constrain $ xk .== xn + fromIntegral dx
        constrain $ yk .== yn + fromIntegral dy
      Between n1 n2 -> do
        let xn1 = fromJust $ Map.lookup n1 xMap
        let yn1 = fromJust $ Map.lookup n1 yMap
        let xn2 = fromJust $ Map.lookup n2 xMap
        let yn2 = fromJust $ Map.lookup n2 yMap
        constrain $ 2 * xk .== xn1 + xn2
        constrain $ 2 * yk .== yn1 + yn2
```

Now, we start by building the list of all nodes we want to solve for, and after solving we get the coordinates of x:

```hs
getDependance :: Position -> [String]
getDependance (Absolute _)    = []
getDependance (Relative _ p)  = [p]
getDependance (Between p1 p2) = [p1, p2]

partTwo :: Input -> IO String
partTwo instructions = do
  res <- satSolve nodes positions
  let x = toRational $ fromJust ("xX" `getModelValue` res :: Maybe AlgReal)
  let y = toRational $ fromJust ("yX" `getModelValue` res :: Maybe AlgReal)
  case (x, y) of
    (xi :% 1, yi :% 1) -> return (show xi ++ "," ++ show yi)
    _                  -> error "Non integer result"
  where
    positions = assocs instructions
    nodes = nub $ map fst positions ++ concatMap (concatMap getDependance . snd) positions
```

And voilà!

## Epilogue

You know what? I love using SBV to solve for problems, but at the same time I kinda think it would be really fun to do it a bit more "manually". But hey, I need to sleep, maybe another time... :p
