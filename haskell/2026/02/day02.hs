import Text.ParserCombinators.Parsec
import Control.Applicative (some)
import Data.List (sortBy)

type ParsedType = String

waypoints :: [Char]
waypoints = (concat . repeat) "roygbv"

findNext :: ([Char], Integer) -> Char -> ([Char], Integer)
findNext (_:w:ws, n) c | w == c = (w:ws, n + 1)
                       | otherwise = findNext (w:ws, n + 1) c

loopThrough :: String -> (String, Integer)
loopThrough = foldl findNext (waypoints, 0)

stage1 :: String -> Integer
stage1 = snd . loopThrough

sortOrder :: Char -> Char -> Ordering
sortOrder 'r' 'r' = EQ
sortOrder 'r' _ = LT
sortOrder _ 'r' = GT
sortOrder 'v' 'v' = EQ
sortOrder 'v' _ = LT
sortOrder _ 'v' = GT
sortOrder 'b' 'b' = EQ
sortOrder 'b' _ = LT
sortOrder _ 'b' = GT
sortOrder 'g' 'g' = EQ
sortOrder 'g' _ = LT
sortOrder _ 'g' = GT
sortOrder 'y' 'y' = EQ
sortOrder 'y' _ = LT
sortOrder _ 'y' = GT
sortOrder 'o' 'o' = EQ
sortOrder 'o' _ = LT
sortOrder _ 'o' = GT

sortProgToMax :: [Char] -> [Char]
sortProgToMax = sortBy sortOrder

stage2 = stage1 . sortProgToMax

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser String
usedParser = some parseChar <* eof

parseChar :: Parser Char
parseChar = (oneOf "roygbv")

test2 = "vbgyor"
test3 = "vvvvvv"
test4 = "vrvbvg"
test5 = "groovyyoyo"
test6 = "roygbvroygbvroygbv"