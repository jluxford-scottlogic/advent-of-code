import Text.ParserCombinators.Parsec
import Control.Applicative (some)
import Data.Numbers.Primes (primeFactors)
import Data.List (transpose, intersect, nub, concat)
import Data.List.Split (chunksOf)

type ParsedType = [[[Char]]]

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

allFull :: [[a]] -> Bool
allFull [] = True
allFull ([]:_) = False
allFull (cs:css) = allFull css

testSplit :: Int -> [[Char]] -> Bool
testSplit n css = allFull . fmap (foldr intersect "roygbv") . transpose . (chunksOf n) $ (css ++ take modDiff (repeat "roygbv")) where
    modDiff = mod (length css) n

testRow :: [[Char]] -> Int
testRow css | minPos < 2 = 1
            | otherwise = minimum [x | x <- [minPos..(length css)], testSplit x css] where
    minPos = length (nub (filter (\x -> length x == 1) css))

stage1 :: [[[Char]]] -> Int
stage1 = sum . (fmap testRow)

stage2 :: [[[Char]]] -> Int
stage2 = testRow . concat

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some ((some parseOption) <* spaces) <* eof

parseOption :: Parser [Char]
parseOption = "roygbv" <$ oneOf "?"
          <|> parseChar

parseChar :: Parser [Char]
parseChar = ((flip (:)) []) <$> (oneOf "roygbv")
