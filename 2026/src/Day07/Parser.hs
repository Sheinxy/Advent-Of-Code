module Day07.Parser (parsePosition, Position (..)) where

import           Text.Parsec        hiding (between)
import           Text.Parsec.String (Parser)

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

parsePosition :: String -> (String, Position)
parsePosition s = case parse position "" s of
  Left err  -> error ("Invalid parsing: " ++ show err)
  Right pos -> pos
