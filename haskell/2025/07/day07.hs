import Text.ParserCombinators.Parsec
import Control.Applicative (some)

-- Nothing = Splitter
-- Just 1 = Filled
-- Just 0 = Empty
type ParsedType = [[Maybe Integer]]

-- ^ is never on edge and ^^ is not present
buildLayer :: [Maybe Integer] -> [Maybe Integer] -> [Maybe Integer]
buildLayer [] [] = []
buildLayer ((Just a):(Just b):(Just c):(Just d):(Just e):ns) ((Just 0):(Just 0):Nothing:(Just 0):(Just 0):ms) = (Just a):(Just (b + c)):Nothing:(Just (c + d)) : (buildLayer ((Just e):ns) ((Just 0):ms))
buildLayer ((Just a):(Just b):(Just c):(Just d):(Just e):ns) ((Just 0):(Just 0):Nothing:(Just 0):Nothing:ms) = (Just a):(Just (b + c)):Nothing:(Just (c + d + e)) : (buildLayer ((Just e):ns) (Nothing:ms))
buildLayer ((Just a):(Just b):(Just c):ns) (Nothing:(Just 0):Nothing:ms) = (Nothing):(Just (a + b + c)) : (buildLayer ((Just c):ns) (Nothing:ms))
buildLayer ((Just a):(Just c):ns) (Nothing:(Just 0):ms) = (Nothing):(Just (a + c)) : (buildLayer ns ms)
buildLayer ((Just a):(Just c):ns) ((Just 0):Nothing:ms) = (Just (a + c)):(buildLayer ((Just c):ns) (Nothing:ms))
buildLayer ((Just n):ns) ((Just 0):ms) = (Just n) : (buildLayer ns ms)
buildLayer (_:ns) (x:ms) = x : (buildLayer ns ms)

stepBeams :: [[Maybe Integer]] -> [[Maybe Integer]]
stepBeams [ms] = [ms]
stepBeams (ns:ms:nss) = ns : (stepBeams ((buildLayer ns ms) : nss))

countSplitsLayer :: [Maybe Integer] -> [Maybe Integer] -> Integer
countSplitsLayer [] [] = 0
countSplitsLayer ((Just n):ns) (Nothing:ms) | n > 0 = 1 + (countSplitsLayer ns ms)
                                            | otherwise = countSplitsLayer ns ms
countSplitsLayer (_:ns) (_:ms) = countSplitsLayer ns ms

countSplits :: [[Maybe Integer]] -> Integer
countSplits [ms] = 0
countSplits (ns:ms:mss) = countSplitsLayer ns ms + (countSplits (ms:mss))

stage1 :: [[Maybe Integer]] -> Integer
stage1 = countSplits . stepBeams

stage2 :: [[Maybe Integer]] -> Integer
stage2 mss = sum (map (\(Just a) -> a) (last (stepBeams mss)))

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some ((some parseCell) <* spaces) <* eof

parseCell :: Parser (Maybe Integer)
parseCell = (Just 0) <$ char '.' 
        <|> (Just 1) <$ char 'S'
        <|> (Nothing) <$ char '^'
