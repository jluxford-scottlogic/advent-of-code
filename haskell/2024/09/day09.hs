import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type ParsedType = [Either (Integer, Integer) Integer]

pullForBlanks :: Integer -> Integer -> ParsedType -> (ParsedType, Integer)
pullForBlanks _ _ [] = ([], 0)
pullForBlanks _ 0 xs = (xs, 0)
pullForBlanks n pull ((Right num):xs) = pullForBlanks n pull xs
pullForBlanks n pull ((Left (id, num):xs)) | pull > num = fmap (+ valNum) (pullForBlanks (n + num) (pull - num) xs)
                                           | pull < num = (Left (id, num - pull):xs, valPull)
                                           | otherwise = (xs, valNum) where
    valPull = ((div ((pull + 1) * pull) 2) + n) * id
    valNum = ((div ((num + 1) * num) 2) + n) * id

matchUp :: Integer -> ParsedType -> Integer
matchUp _ [] = 0
matchUp n ((Left (id, num)):xs) = ((div ((num + 1) * num) 2) + n) * id + matchUp (n + num) xs
matchUp n ((Right num):xs) = val + matchUp (n + num) (reverse newList) where
    (newList, val) = pullForBlanks n num (reverse xs)

stage1 :: ParsedType -> Integer
stage1 = matchUp (-1)

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile (usedParser 0) f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile (usedParser 0) "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile (usedParser 0) "input.txt"

usedParser :: Integer -> Parser ParsedType
usedParser n = [] <$ eof 
         <|> ((:) . Left . (n,)) <$> parseDigit <*> (usedParserRight (n + 1))

usedParserRight :: Integer -> Parser ParsedType
usedParserRight n = [] <$ eof
              <|> ((:) . Right) <$> parseDigit <*> (usedParser n)

parseDigit :: Parser Integer
parseDigit = (read . (:[])) <$> (oneOf ['0'..'9'])