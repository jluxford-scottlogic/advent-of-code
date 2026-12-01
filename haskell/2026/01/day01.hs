import Text.ParserCombinators.Parsec
import Control.Applicative (some)
import Data.Map.Strict (empty, upsert, toList, Map)
import Data.List (sort)
import Data.Tuple (swap)

type ParsedType = [Int]

incMap :: Maybe Int -> Int
incMap Nothing = 1
incMap (Just n) = n + 1

makeMap :: [Int] -> Map Int Int
makeMap [] = empty
makeMap (x:xs) = upsert incMap x (makeMap xs)

unwrapMap :: Map Int Int -> [(Int, Int)]
unwrapMap = fmap swap . toList

findMax :: Int -> [(Int, Int)] -> [(Int, Int)]
findMax n [] = []
findMax n (x:xs) = take n ((reverse . sort) (x:(findMax n xs)))

prodResult :: [(Int, Int)] -> Int
prodResult = product . (fmap snd)

stage1 :: [Int] -> Int
stage1 = prodResult . findMax 3 . unwrapMap . makeMap

findMin :: Int -> [(Int, Int)] -> [(Int, Int)]
findMin n [] = []
findMin n (x:xs) = take n (sort (x:(findMin n xs)))

stage2 :: [Int] -> Int
stage2 = prodResult . findMin 3 . unwrapMap . makeMap

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some (parseNum <* spaces) <* eof

parseNum :: Parser Int
parseNum = read <$> (some (oneOf ('-':['0'..'9'])))