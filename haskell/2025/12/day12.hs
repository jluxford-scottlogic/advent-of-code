import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type Present = [[Bool]]

type ParsedType = ([Present])

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = undefined

parseNum :: Parser Integer
parseNum = read <$> (some (oneOf ('-':['0'..'9'])))