import Text.ParserCombinators.Parsec
import Control.Applicative (some)
import Data.List (sort, elem, nub)

type ParsedType = [(Integer, Integer, Integer)]

eucliDistance :: (Integer, Integer, Integer) -> (Integer, Integer, Integer) -> Integer
eucliDistance (x1, y1, z1) (x2, y2, z2) = ((x1 - x2) * (x1 - x2)) + ((y1 - y2) * (y1 - y2)) + ((z1 - z2) * (z1 - z2))

allDistances :: [(Int, (Integer, Integer, Integer))] -> [(Integer, (Int, Int))]
allDistances ns = sort [(eucliDistance c1 c2, (i1, i2)) | (i1, c1) <- ns, (i2, c2) <- ns, i1 < i2]

combineCircuits :: [Int] -> Int -> [[Int]] -> [[Int]]
combineCircuits ns x (ms:mss) | elem x ms = (nub (ns ++ ms)) : mss
                              | otherwise = ms : (combineCircuits ns x mss)

addSmallestToCircuit :: (Int, Int) -> [[Int]] -> [[Int]]
addSmallestToCircuit (x, y) [] = [[x, y]]
addSmallestToCircuit (x, y) (ns:nss) | elem x ns && elem y ns = (ns:nss)
                                     | elem x ns && elem y (concat nss) = combineCircuits ns y nss
                                     | elem x ns = (y:ns):nss
                                     | elem y ns && elem x (concat nss) = combineCircuits ns x nss
                                     | elem y ns = (x:ns):nss
                                     | otherwise = ns : (addSmallestToCircuit (x, y) nss)

makeCircuits :: Int -> [(Int, (Integer, Integer, Integer))] -> [[Int]]
makeCircuits x ns = foldr addSmallestToCircuit [] distances where
    distances = take x (fmap snd (allDistances ns))

stage1 :: Int -> ParsedType -> Int
stage1 x = product . (take 3) . reverse . sort . (fmap length) . (makeCircuits x) . (zip [0..])

combineAndCheck :: Int -> [[Int]] -> [(Int, Int)] -> (Int, Int)
combineAndCheck lim xs (y:ys) | length (addSmallestToCircuit y xs) == 1 && (length ((addSmallestToCircuit y xs) !! 0) == lim) = y
                              | otherwise = combineAndCheck lim (addSmallestToCircuit y xs) ys

combineUntilAllConnected :: [(Int, (Integer, Integer, Integer))] -> (Int, Int)
combineUntilAllConnected ns = combineAndCheck (length ns) xs distances where
    (a:b:distances) = (fmap snd (allDistances ns))
    xs = addSmallestToCircuit b (addSmallestToCircuit a [])


stage2 :: ParsedType -> Integer
stage2 ns = xx * yx where
    (x, y) = combineUntilAllConnected . (zip [0..]) $ ns
    (xx,_,_) = ns !! x
    (yx,_,_) = ns !! y

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some (parseCoords <* spaces) <* eof

parseCoords :: Parser (Integer, Integer, Integer)
parseCoords = (,,) <$> parseNum <* char ',' <*> parseNum <* char ',' <*> parseNum

parseNum :: Parser Integer
parseNum = read <$> (some (oneOf ['0'..'9']))