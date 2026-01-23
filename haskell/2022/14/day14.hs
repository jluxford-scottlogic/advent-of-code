import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type Coord = (Int, Int)

type ParsedType = [[Coord]]

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some (parseLine <* (many space)) <* eof

parseLine :: Parser [Coord]
parseLine = some (parseCoord <* many (oneOf " ->"))

parseCoord :: Parser Coord
parseCoord = (,) <$> parseNum <* string "," <*> parseNum

parseNum :: Parser Int
parseNum = read <$> (some (oneOf ['0'..'9']))