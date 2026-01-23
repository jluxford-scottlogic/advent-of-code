import Text.ParserCombinators.Parsec
import Control.Applicative (some)
import Data.Bifunctor
import Data.List (sortBy, nub, sort)

type ParsedType = [[Pipe]]

data Pipe = Con (Dir, Dir) | Ground | Start
    deriving (Show, Eq)
    
data Dir = N | W | E | S
    deriving (Show, Eq)

dirToAdj :: Dir -> (Int, Int) -> (Int, Int)
dirToAdj N (r, c) = (r - 1, c)
dirToAdj E (r, c) = (r, c + 1)
dirToAdj S (r, c) = (r + 1, c)
dirToAdj W (r, c) = (r, c - 1)

pipeToAdj :: Pipe -> ((Int, Int),(Int, Int)) -> Maybe ((Int, Int),(Int, Int))
pipeToAdj Ground _ = Nothing
pipeToAdj Start _ = Nothing
pipeToAdj (Con (d1, d2)) (old, new) | dirToAdj d1 new == old = Just (new, (dirToAdj d2 new))
                                    | dirToAdj d2 new == old = Just (new, (dirToAdj d1 new))
                                    | otherwise = Nothing

moveLocation :: [[[(Int, Int) -> (Int, Int)]]] -> (Int, Int) -> (Int, Int) -> (Int, Int)
moveLocation fs = undefined

convDirToFunction :: [[Pipe]] -> ((Int, Int), (Int, Int)) -> Maybe ((Int, Int), (Int, Int))
convDirToFunction ps cs@(prev, (r,c)) | r >= 0 && c >= 0 = pipeToAdj (ps !! r !! c) cs
                                      | otherwise = Nothing

repApplication :: (((Int, Int), (Int, Int)) -> Maybe ((Int, Int), (Int, Int))) -> Maybe ((Int, Int), (Int, Int)) -> Int
repApplication f Nothing = 0
repApplication f cs = 1 + (repApplication f (cs >>= f))

findStart :: [[Pipe]] -> (Int, Int)
findStart ([]:pss) = bimap (+1) (\a -> a - (length (head pss))) (findStart pss)
findStart ((Start:ps):pss) = (0,0)
findStart ((p:ps):pss) = bimap (id) (+1) (findStart (ps:pss))

stage1 :: ParsedType -> Int
stage1 ps = div (sum (fmap ((+1) . (repApplication (convDirToFunction ps))) allDirs)) 4 where
    s = findStart ps
    allDirs = [convDirToFunction ps (s, ts s) | ts <- allDirFuncs]

traceFullLength :: (((Int, Int), (Int, Int)) -> Maybe ((Int, Int), (Int, Int))) -> Maybe ((Int, Int), (Int, Int)) -> [(Int, Int)]
traceFullLength f Nothing = []
traceFullLength f cs@(Just (prev,new)) = prev : (traceFullLength f (cs >>= f))

calcDir :: Bool -> [(Int, Int)] -> Int -> Int
calcDir _ [] _ = 0
calcDir b ((lc,uc):cs) k | b = lc - k + calcDir (not b) cs (uc + 1)
                         | otherwise = calcDir (not b) cs (uc + 1)

calcDirInit :: [(Int, Int)] -> Int
calcDirInit [] = 0
calcDirInit ((lc,uc):cs) = calcDir True cs (uc + 1)

stage2Test :: ParsedType -> [(Int, Int)]
stage2Test ps = head (sortBy (\a -> \b -> compare (length b) (length a)) (fmap ((s:) . (traceFullLength (convDirToFunction ps))) allDirs)) where
    s = findStart ps
    allDirs = [convDirToFunction ps (s, ts s) | ts <- allDirFuncs]

addTo :: Int -> (Int, Int) -> [[(Int, Int)]] -> [[(Int, Int)]]
addTo n c [] = addTo n c [[]]
addTo 0 c (cs:css) = (c:cs):css
addTo n c (cs:css) = cs : (addTo (n - 1) c css)

startRun :: Int -> Int -> Int -> [(Int, Int)] -> [[(Int, Int)]]
startRun r lc uc [] = addTo r (lc, uc) []
startRun r lc uc ((r1,c2):traces) | r == r1 && c2 > uc = startRun r lc c2 traces
                                  | r == r1 && c2 < lc = startRun r c2 uc traces
                                  | otherwise = addTo r (lc, uc) (dealWithTraces ((r1,c2):traces))

dealWithTraces :: [(Int, Int)] -> [[(Int, Int)]]
dealWithTraces [(r,c)] = addTo r (c, c) []
dealWithTraces ((r1,c1):(r2,c2):traces) | r1 == r2 = startRun r1 (min c1 c2) (max c1 c2) traces
                                        | otherwise = addTo r1 (c1, c1) (dealWithTraces ((r2,c2):traces))

-- stage2 :: ParsedType -> [Int]
stage2 ps = (fmap sort) . dealWithTraces $ traces where
    s = findStart ps
    allDirs = [convDirToFunction ps (s, ts s) | ts <- allDirFuncs]
    traces = head (sortBy (\a -> \b -> compare (length b) (length a)) (fmap ((s:) . (traceFullLength (convDirToFunction ps))) allDirs))

allDirFuncs = fmap (uncurry bimap) [((+1), id), (id, (+1)), (\a -> (a-1), id), (id, \a -> (a-1))]

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedTestN :: Int -> IO (Either ParseError ParsedType)
parsedTestN n = parseFromFile usedParser ("test" ++ show n ++ ".txt")

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some (parseLine <* spaces) <* eof

parseLine :: Parser [Pipe]
parseLine = some parsePipe

parsePipe :: Parser Pipe
parsePipe = Ground <$ char '.'
        <|> Start <$ char 'S'
        <|> (Con (N, E)) <$ char 'L'
        <|> (Con (N, S)) <$ char '|'
        <|> (Con (N, W)) <$ char 'J'
        <|> (Con (E, S)) <$ char 'F'
        <|> (Con (E, W)) <$ char '-'
        <|> (Con (S, W)) <$ char '7'