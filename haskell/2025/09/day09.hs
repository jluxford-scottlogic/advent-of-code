import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type ParsedType = [(Integer, Integer)]

allAreas :: [(Integer, Integer)] -> [Integer]
allAreas ns = [(abs (x1 - x2) + 1) * (abs (y1 - y2) + 1) | (x1, y1) <- ns, (x2, y2) <- ns]

stage1 :: [(Integer, Integer)] -> Integer
stage1 = maximum . allAreas

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some (parsePair <* spaces) <*eof

parsePair :: Parser (Integer, Integer)
parsePair = (,) <$> parseNum <* char ',' <*> parseNum

parseNum :: Parser Integer
parseNum = read <$> (some (oneOf ('-':['0'..'9'])))