import Text.ParserCombinators.Parsec
import Control.Applicative (some)
import Data.List (sortBy, elem)

type ParsedType = [([Bool], [[Int]], [Int])]

switchAsBool :: Int -> Int -> [Int] -> [Bool]
switchAsBool n lim [] | lim == n = []
                      | otherwise = False : (switchAsBool (n + 1) lim [])
switchAsBool n lim (s:ss) | lim == n = []
                          | n == s = True : (switchAsBool (n + 1) lim ss)
                          | otherwise = False : (switchAsBool (n + 1) lim (s:ss))

switchConvert = switchAsBool 0

applyAcross :: (Bool -> Bool -> Bool) -> [Bool] -> [Bool] -> [Bool]
applyAcross f [] [] = []
applyAcross f (a:as) (b:bs) = f a b : (applyAcross f as bs)

allOptions :: Int -> [[Bool]]
allOptions 0 = [[]]
allOptions n = fmap (True:) prevs ++ fmap (False:) prevs where
    prevs = (allOptions (n-1))

numberOfTrue :: [Bool] -> Int
numberOfTrue [] = 0
numberOfTrue (True:bs) = 1 + (numberOfTrue bs)
numberOfTrue (False:bs) = numberOfTrue bs

smallestNumber :: [Bool] -> [Bool] -> Ordering
smallestNumber as bs | numberOfTrue as < numberOfTrue bs = LT
                     | numberOfTrue as > numberOfTrue bs = GT
                     | otherwise = EQ


sortedAllOptions :: Int -> [[Bool]]
sortedAllOptions = sortBy smallestNumber . allOptions

checkOption :: [Bool] -> [Bool] -> [[Bool]] -> Bool
checkOption [] bs [] = not (foldr (||) False bs)
checkOption (True:fs) bs (ss:sss) = checkOption fs (applyAcross (/=) bs ss) sss
checkOption (False:fs) bs (_:sss) = checkOption fs bs sss

runAllOptions :: [[Bool]] -> [Bool] -> [[Bool]] -> Int
runAllOptions (fs:fss) bs sss | checkOption fs bs sss = numberOfTrue fs
                              | otherwise = runAllOptions fss bs sss

findSmallestSwitches :: ([Bool], [[Int]], [Int]) -> Int
findSmallestSwitches (bs, iss, _) = runAllOptions (sortedAllOptions (length iss)) bs (fmap (switchConvert (length bs)) iss)

stage1 :: [([Bool], [[Int]], [Int])] -> Int
stage1 = sum . (fmap findSmallestSwitches)

addOneToEach :: [Int] -> [Int] -> [[Int]]
addOneToEach [l] [n] | l > n = [[n + 1]]
                     | otherwise = []
addOneToEach (l:ls) (n:ns) | l > n = ((n + 1):ns) : (fmap (n:) (addOneToEach ls ns))
                           | otherwise = fmap (n:) (addOneToEach ls ns)

allMultiOption :: Int -> Int -> [Int] -> [[Int]]
allMultiOption size 0 limits = [take size [0,0..]]
allMultiOption size lim limits = concatMap (addOneToEach limits) (allMultiOption size (lim - 1) limits)

sortedMultiOption :: Int -> Int -> [Int] -> [[Int]]
sortedMultiOption size lower limits = allMultiOption size lower limits

matchSat :: [Int] -> [Int] -> Int
matchSat [] _ = 0
matchSat (0:ns) (k:ks) = k + (matchSat (fmap (\a -> a - 1) ns) ks)
matchSat ns (k:ks) = matchSat (fmap (\a -> a - 1) ns) ks

satOption :: [[Int]] -> [Int] -> (Int, Int) -> Bool
satOption ys ms (n, k) = k == matchSat allowedYs ms where
    allowedYs = fmap fst (filter (\(x,xs) -> elem n xs) (zip [0..] ys))

generateAllSatOptions :: ([Bool], [[Int]], [Int]) -> [Int] -> Bool
generateAllSatOptions (_, is, ks) ns = and ((fmap (satOption is ns)) zippedKs) where
    zippedKs = zip [0..] ks

testAll :: ([Bool], [[Int]], [Int]) -> [Int]
testAll inp = (filter (generateAllSatOptions inp) (allMultiOption 6 10 [3,3,3,3,3,3])) !! 0

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some (parseLine <* spaces) <* eof

parseLine :: Parser ([Bool], [[Int]], [Int])
parseLine = (,,) <$> (char '[' *> parseReq <* char ']') <*> (spaces *> parseSwitches) <*> (char '{' *> parseJolts)

parseReq :: Parser [Bool]
parseReq = some (True <$ char '#' <|> False <$ char '.')

parseSwitches :: Parser [[Int]]
parseSwitches = some (char '(' *> parseSwitch <* spaces)

parseSwitch :: Parser [Int]
parseSwitch = some (parseNum <* oneOf ",)")

parseJolts :: Parser [Int]
parseJolts = some (parseNum <* oneOf ",}")

parseNum :: Parser Int
parseNum = read <$> (some (oneOf ('-':['0'..'9'])))