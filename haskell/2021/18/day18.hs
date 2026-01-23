import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type ParsedType = [SFNum]

data SFNum = SFNum Int (Either Int SFNum) (Either Int SFNum)
    deriving (Eq)
    -- deriving (Show, Eq)

data LR = L | R
    deriving (Show, Eq)

instance Show SFNum where
    show (SFNum n s1 s2) = ('[' : show n) ++ (':' : showAdj s1) ++ (',' : showAdj s2) ++ "]" where
        showAdj (Left n) = show n
        showAdj (Right k) = show k

split :: SFNum -> SFNum
split (SFNum n (Left l) (Left r)) | l > n = SFNum n (Right (SFNum (n + 1) (Left (div l 2)) (Left (div l 2 + mod l 2)))) (Left r)
                                  | r > n = SFNum n (Left l) (Right (SFNum (n + 1) (Left (div r 2)) (Left (div r 2 + mod r 2))))
                                  | otherwise = undefined
split (SFNum n (Left v) (Right r)) | v > 9 = SFNum n (Right (SFNum (n + 1) (Left (div v 2)) (Left (div v 2 + mod v 2)))) (Right r)
                                   | otherwise = SFNum n (Left v) (Right (split r))
split (SFNum n (Right l) (Left v)) | hasGT 9 l = SFNum n (Right (split l)) (Left v)
                                   | v > 9 = SFNum n (Right l) (Right (SFNum (n + 1) (Left (div v 2)) (Left (div v 2 + mod v 2))))
                                   | otherwise = undefined
split (SFNum n (Right l) (Right r)) | hasGT 9 l = SFNum n (Right (split l)) (Right r)
                                    | hasGT 9 r = SFNum n (Right l) (Right (split r))
                                    | otherwise = undefined

calcBothLeft :: (Either Int SFNum) -> (Int, Int)
calcBothLeft (Right (SFNum _ (Left l) (Left r))) = (l,r)
calcBothLeft _ = undefined

explodeTrace :: SFNum -> ([LR], (Int, Int), SFNum)
explodeTrace (SFNum n l r) | n == 3 && hasDepthVal 4 l = ([L], calcBothLeft l, (SFNum n (Left 0) r))
                           | n == 3 && hasDepthVal 4 r = ([R], calcBothLeft r, (SFNum n l (Left 0)))
                           | hasDepthVal 4 l = fmap (\x -> SFNum n (Right x) r) (addFst L (explodeTrace' l))
                           | hasDepthVal 4 r = fmap (SFNum n l . Right) (addFst R (explodeTrace' r))
                           | otherwise = undefined where
        addFst :: a -> ([a], b, c) -> ([a], b, c)
        addFst a (as, b, c) = (a:as, b, c)
        explodeTrace' :: (Either Int SFNum) -> ([LR], (Int, Int), SFNum)
        explodeTrace' (Right n) = explodeTrace n

-- flipAll :: [LR] -> [LR]
-- flipAll [] = []
-- flipAll (L:xs) = R : (flipAll xs)
-- flipAll (R:xs) = L : (flipAll xs)

convFirstDiffTo :: LR -> [LR] -> Maybe [LR]
convFirstDiffTo _ [] = Nothing
convFirstDiffTo L (R:xs) = Just (L:xs)
convFirstDiffTo R (L:xs) = Just (R:xs)
convFirstDiffTo L (L:xs) = fmap (R :) (convFirstDiffTo L xs)
convFirstDiffTo R (R:xs) = fmap (L :) (convFirstDiffTo R xs)

exTrace :: [LR] -> Int -> SFNum -> SFNum
exTrace [] _ n = undefined
exTrace (L:__) v (SFNum n (Left l) r) = SFNum n (Left (l + v)) r
exTrace (L:xs) v (SFNum n (Right l) r) = SFNum n (Right (exTrace xs v l)) r
exTrace (R:__) v (SFNum n l (Left r)) = SFNum n l (Left (r + v))
exTrace (R:xs) v (SFNum n l (Right r)) = SFNum n l (Right (exTrace xs v r))

executeTrace :: Maybe [LR] -> Int -> SFNum -> SFNum
executeTrace Nothing _ n = n
executeTrace (Just xs) v n = exTrace xs v n

explode :: SFNum -> SFNum
explode n = rAdjN where
    (trace, (lVal, rVal), newN) = explodeTrace n
    lAdjN = executeTrace (fmap (reverse . (R:)) (convFirstDiffTo L (reverse trace))) lVal newN
    rAdjN = executeTrace (fmap (reverse . (L:)) (convFirstDiffTo R (reverse trace))) rVal lAdjN

hasDepthVal :: Int -> (Either Int SFNum) -> Bool
hasDepthVal v (Right n) = hasDepth v n
hasDepthVal _ (Left _) = False

hasDepth :: Int -> SFNum -> Bool
hasDepth v (SFNum n l r) = n == v || hasDepthVal v l || hasDepthVal v r

hasGTVal :: Int -> (Either Int SFNum) -> Bool
hasGTVal v (Right n) = hasGT v n
hasGTVal v (Left n) = n > v

hasGT :: Int -> SFNum -> Bool
hasGT v (SFNum _ l r) = hasGTVal v l || hasGTVal v r

reduceTest :: SFNum -> SFNum
reduceTest n | hasDepth 4 n = explode n
             | hasGT 9 n = split n
             | otherwise = n

reduce :: SFNum -> SFNum
reduce n | hasDepth 4 n = reduce (explode n)
         | hasGT 9 n = reduce (split n)
         | otherwise = n

add :: SFNum -> SFNum -> SFNum
add n m = reduce (SFNum 0 (Right (fmapDepth (+1) n)) (Right (fmapDepth (+1) m)))

fmapDepthVal :: (Int -> Int) -> (Either Int SFNum) -> (Either Int SFNum)
fmapDepthVal f (Right sfn) = Right (fmapDepth f sfn)
fmapDepthVal _ n = n

fmapDepth :: (Int -> Int) -> SFNum -> SFNum
fmapDepth f (SFNum n l r) = SFNum (f n) (fmapDepthVal f l) (fmapDepthVal f r)

magnitudeVal :: (Either Int SFNum) -> Int
magnitudeVal (Left n) = n
magnitudeVal (Right n) = magnitude n

magnitude :: SFNum -> Int
magnitude (SFNum _ l r) = 3 * (magnitudeVal l) + 2 * (magnitudeVal r)

sumAll :: ParsedType -> SFNum
sumAll (x:xs) = (foldl add x xs)

stage1 :: ParsedType -> Int
stage1 = magnitude . sumAll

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
usedParser = some ((parseSFNum 0) <* spaces) <* eof

-- parseSFNum :: Parser (Int, SFNum)
-- parseSFNum = between (string "[") (string "]") parseBetween where
--     parseBetween = do
--         (l, lv) <- parseEither
--         _ <- string ","
--         (r, rv) <- parseEither
--         return (1 + (max l r), (SFNum (max l r) lv rv))

-- parseEither :: Parser (Int, Either Int SFNum)
-- parseEither = ((0,) . Left) <$> parseNum <|> parseRight where
--     parseRight = do
--         (n, v) <- parseSFNum
--         return (n, Right v)

parseSFNum :: Int -> Parser SFNum
parseSFNum n = between (string "[") (string "]") ((SFNum n) <$> (parseEither n) <* string "," <*> (parseEither n))

parseEither :: Int -> Parser (Either Int SFNum)
parseEither n = Left <$> parseNum 
            <|> Right <$> (parseSFNum (n + 1))

parseNum :: Parser Int
parseNum = read <$> (some (oneOf ('-':['0'..'9'])))

val1 = SFNum 0 (Right (SFNum 1 (Right (SFNum 2 (Right (SFNum 3 (Left 4) (Left 3))) (Left 4))) (Left 4))) (Right (SFNum 1 (Left 7) (Right (SFNum 2 (Right (SFNum 3 (Left 8) (Left 4))) (Left 9)))))
val2 = SFNum 0 (Right (SFNum 1 (Right (SFNum 2 (Right (SFNum 3 (Right (SFNum 4 (Left 4) (Left 3))) (Left 4))) (Left 4))) (Right (SFNum 2 (Left 7) (Right (SFNum 3 (Right (SFNum 4 (Left 8) (Left 4))) (Left 9))))))) (Right (SFNum 1 (Left 1) (Left 1)))

exp1 = SFNum 0 (Right (SFNum 1 (Right (SFNum 2 (Right (SFNum 3 (Right (SFNum 4 (Left 9) (Left 8))) (Left 1))) (Left 2))) (Left 3))) (Left 4)
exp2 = SFNum 0 (Left 7) (Right (SFNum 1 (Left 6) (Right (SFNum 2 (Left 5) (Right (SFNum 3 (Left 4) (Right (SFNum 4 (Left 3) (Left 2)))))))))
exp3 = SFNum 0 (Right (SFNum 1 (Left 6) (Right (SFNum 2 (Left 5) (Right (SFNum 3 (Left 4) (Right (SFNum 4 (Left 3) (Left 2))))))))) (Left 1)
exp4 = SFNum 0 (Right (SFNum 1 (Left 3) (Right (SFNum 2 (Left 2) (Right (SFNum 3 (Left 1) (Right (SFNum 4 (Left 7) (Left 3))))))))) (Right (SFNum 1 (Left 6) (Right (SFNum 2 (Left 5) (Right (SFNum 3 (Left 4) (Right (SFNum 4 (Left 3) (Left 2)))))))))
exp5 = SFNum 0 (Right (SFNum 1 (Left 3) (Right (SFNum 2 (Left 2) (Right (SFNum 3 (Left 8) (Left 0))))))) (Right (SFNum 1 (Left 9) (Right (SFNum 2 (Left 5) (Right (SFNum 3 (Left 4) (Right (SFNum 4 (Left 3) (Left 2)))))))))
exp6 = SFNum 0 (Right (SFNum 1 (Right (SFNum 2 (Right (SFNum 3 (Right (SFNum 4 (Left 1) (Left 1))) (Right (SFNum 4 (Left 2) (Left 2))))) (Right (SFNum 3 (Left 3) (Left 3))))) (Right (SFNum 2 (Left 4) (Left 4))))) (Right (SFNum 1 (Left 5) (Left 5)))

