import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type ParsedType = [[Bool]]

checkRowForCorner :: Int -> [Bool] -> Int
checkRowForCorner n xs | length xs <= n = 0
                       | xs !! n = 1
                       | otherwise = 0

checkCellForSquare :: Int -> [[Bool]] -> [Bool] -> Int
checkCellForSquare n [] _ = 0
checkCellForSquare n _ [] = 0
checkCellForSquare n ((True:xs):xss) (True:ys) = checkRowForCorner n (True:xs) + checkCellForSquare (n+1) xss ys
checkCellForSquare n ((x:xs):xss) (y:ys) = checkCellForSquare (n+1) xss ys

iterateRow :: [[Bool]] -> Int
iterateRow ([]:_) = 0
iterateRow ((True:xs):xss) = checkCellForSquare 1 xss xs + iterateRow (xs:(fmap tail xss))
iterateRow ((False:xs):xss) = iterateRow (xs:(fmap tail xss))

iterateCells :: ([[Bool]] -> Int) -> [[Bool]] -> Int
iterateCells f [] = 0
iterateCells f (xs:xss) = f (xs:xss) + iterateCells f xss

stage1 = iterateCells iterateRow

bitOp :: Bool -> Int
bitOp True = 1
bitOp False = 0

checkCell :: Int -> Int -> [[Bool]] -> Int
checkCell w h xss | length xss <= h = 0 
                  | otherwise = bitOp x where
    xs = xss !! h
    x = length xs > w && w >= 0 && xs !! w


checkRotation :: Int -> [[Bool]] -> (Int,Int) -> Int
checkRotation n xss (w,h) = checkCell (n - w) (h - 1) xss 
                          * checkCell (n + h) (w - 1) xss
                          * checkCell (n + h - w) (w + h - 1) xss

checkCellForSquareRotate :: Int -> [[Bool]] -> Int
checkCellForSquareRotate _ [] = 0
checkCellForSquareRotate n xss = sum (fmap (checkRotation n xss) combs) where
    maxWidth = min (length xss) (n + 1)
    maxHeight = min (length xss) (length (head xss) - n + 1)
    combs = [(w,h) | w <- [1..maxWidth], h <- [1..maxHeight], w + h < (length xss + 1)]

iterateRowRotate :: Int -> [[Bool]] -> Int
iterateRowRotate _ ([]:_) = 0
iterateRowRotate n ((True:xs):xss) = checkCellForSquareRotate n xss + checkCellForSquare 1 (fmap (drop n) xss) xs + iterateRowRotate (n+1) (xs:xss)
iterateRowRotate n ((False:xs):xss) = iterateRowRotate (n+1) (xs:xss)

stage2 (bs:bss) = iterateCells (iterateRowRotate 0) (bs:bss)

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedTestInst :: String -> IO (Either ParseError ParsedType)
parsedTestInst n = parseFromFile usedParser ("tests/" ++ n ++ ".txt")

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some (some parseCell <* spaces) <* eof

parseCell :: Parser Bool
parseCell = True <$ oneOf "#"
       <|> False <$ oneOf "."