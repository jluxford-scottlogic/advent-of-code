import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type ParsedType = [[Cell]]

data Cell = Empty Light | SplitterUD Light | SplitterLR Light | MirrorBack Light | MirrorForward Light

type Light = [[Bool]]
deadCell = [[False, False],[False, False]]

lightCell :: Cell -> Cell
lightCell (Empty [[e, w],[n, s]]) = Empty [[True, w],[n, s]]
lightCell (SplitterUD [[e, w],[n, s]]) = SplitterUD [[e, w],[True, True]]
lightCell (SplitterLR [[e, w],[n, s]]) = SplitterLR [[True, w],[n, s]]
lightCell (MirrorBack [[e, w],[n, s]]) = MirrorBack [[e, w],[n, True]]
lightCell (MirrorForward [[e, w],[n, s]]) = MirrorForward [[e, w],[True, s]]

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