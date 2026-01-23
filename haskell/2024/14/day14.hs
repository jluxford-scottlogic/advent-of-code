import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type ParsedType = [((Int, Int), (Int, Int))]

quadTest :: Int -> Int -> Int -> Int -> (Int -> Int -> Bool) -> Bool
quadTest steps lim start vel f = f (mod (start + vel * steps) lim) (div lim 2)

findQuadrant :: Int -> (Int, Int) -> ((Int, Int), (Int, Int)) -> (Int, Int, Int, Int) -> (Int, Int, Int, Int)
findQuadrant steps (xLim, yLim) ((xS, yS), (xV, yV)) (q1, q2, q3, q4) 
    | quadTestX (<) && quadTestY (<) = (q1 + 1, q2, q3, q4)
    | quadTestX (>) && quadTestY (<) = (q1, q2 + 1, q3, q4)
    | quadTestX (<) && quadTestY (>) = (q1, q2, q3 + 1, q4)
    | quadTestX (>) && quadTestY (>) = (q1, q2, q3, q4 + 1)
    | otherwise = (q1, q2, q3, q4) 
        where
            quadTestX = quadTest steps xLim xS xV
            quadTestY = quadTest steps yLim yS yV

quadrants :: Int -> (Int, Int) -> ParsedType -> (Int, Int, Int, Int)
quadrants steps lims = foldr (findQuadrant steps lims) (0,0,0,0)

stage1 :: Int -> (Int, Int) -> ParsedType -> Int
stage1 steps lims cs = q1 * q2 * q3 * q4 where
    (q1, q2, q3, q4) = quadrants steps lims cs

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some (parseRow <* many space) <* eof

parseRow :: Parser ((Int, Int), (Int, Int))
parseRow = (,) <$> (parseNumPair 'p') <* spaces <*> (parseNumPair 'v')

parseNumPair :: Char -> Parser (Int, Int)
parseNumPair c = (,) <$ string (c:"=") <*> parseNum <* string "," <*> parseNum

parseNum :: Parser Int
parseNum = read <$> (some (oneOf ('-':['0'..'9'])))