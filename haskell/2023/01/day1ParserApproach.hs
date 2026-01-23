import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type ParsedType = [[Int]]

digititseAndRev :: [Int] -> Int
digititseAndRev (x:xs) = x * 10 + y where
    (y:_) = reverse (x:xs)

stage1 :: ParsedType -> Int
stage1 = sum . (fmap digititseAndRev)

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedTest2 :: IO (Either ParseError ParsedType)
parsedTest2 = parseFromFile usedParser "test2.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = many (parseLine <* (many space)) <* eof

parseLine :: Parser [Int]
parseLine = some (parseAlpha *> parseNum <* parseAlpha)

parseAlpha :: Parser String
parseAlpha = many (try (oneOf ['a'..'z']))

parseNum :: Parser Int
parseNum = (read . (:[])) <$> (oneOf (['0'..'9']))

parsedTestS2 :: IO (Either ParseError [[Int]])
parsedTestS2 = parseFromFile usedParser2 "test.txt"

parsedTestS22 :: IO (Either ParseError [[Int]])
parsedTestS22 = parseFromFile usedParser2 "test2.txt"

parsedInputS2 :: IO (Either ParseError [[Int]])
parsedInputS2 = parseFromFile usedParser2 "input.txt"

usedParser2 :: Parser [[Int]]
usedParser2 = some (parseLine2) <* eof

parseLine2 :: Parser [Int]
parseLine2 = (:) <$> (manySkipTill (oneOf ['a'..'z']) parseNum2) <*> parseLine2 <|> [] <$ (some space)

manySkipTill :: Parser a -> Parser b -> Parser b
manySkipTill p end = end <|> (p >>= \_ -> (manySkipTill p end))

parseNum2 :: Parser Int
parseNum2 = (read . (:[])) <$> (oneOf (['0'..'9']))
       <|> 1 <$ try (string "on") <* (lookAhead (try (string "e")))
       <|> 2 <$ try (string "tw") <* (lookAhead (try (string "o")))
       <|> 3 <$ try (string "thre") <* (lookAhead (try (string "e")))
       <|> 4 <$ try (string "four")
       <|> 5 <$ try (string "fiv") <* (lookAhead (try (string "e")))
       <|> 6 <$ try (string "six")
       <|> 7 <$ try (string "seve") <* (lookAhead (try (string "n")))
       <|> 8 <$ try (string "eigh") <* (lookAhead (try (string "t")))
       <|> 9 <$ try (string "nin") <* (lookAhead (try (string "e")))