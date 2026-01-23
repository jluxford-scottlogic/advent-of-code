import Text.ParserCombinators.Parsec
import Control.Applicative (some)
import Data.List (nub)
import MoveArr

type ParsedType = [[Cell]]

data Cell = Wall | Unseen | Visited Int
    deriving (Show, Eq)

setUpArr :: ParsedType -> Maybe (MoveArr Cell)
setUpArr = (stepThroughTill (== (Visited 1))) . fromArr

nextDir :: (Int, Int) -> (Int, Int)
nextDir (0,-1) = (1,0)
nextDir (1,0)  = (0,1)
nextDir (0,1)  = (-1,0)
nextDir (-1,0) = (0,-1)

doubDir :: (Int, Int) -> (Int, Int)
doubDir (x, y) = (2 * x, 2 * y)

isVisited :: Maybe Cell -> Bool
isVisited (Just (Visited _)) = True
isVisited _ = False

visitedCell :: MoveArr Cell -> Int
visitedCell (Arr (MoveList ssa (MoveList sa (Visited n) as) ass)) = n

moveThrough :: (Int, Int) -> MoveArr Cell -> MoveArr Cell
moveThrough dir arr | nextCell == (Just Wall) = moveThrough (nextDir dir) arr
                    | nextCell == Nothing = arr
                    | isVisited nextCell = moveThrough dir (sameLoc newArr)
                    | otherwise = moveThrough dir (upLoc newArr) where
                        nextCell = peekXY dir arr
                        Visited n = currCell arr
                        Just newArr = stepXY dir arr
                        upLoc = updateLoc (const (Visited (n+1)))
                        sameLoc = updateLoc (const (Visited n))

stage1 :: ParsedType -> (Maybe Int)
stage1 = fmap (visitedCell . (moveThrough (0,-1))) . setUpArr

isLoop :: Maybe Cell -> Int -> Bool
isLoop (Just (Visited n)) k = n == k
isLoop _ _ = False

isJust :: Maybe a -> Bool
isJust (Just _) = True
isJust Nothing = False

moveThroughLoopCheck :: (Int, Int) -> Maybe (MoveArr Cell) -> Bool
moveThroughLoopCheck _ Nothing = False
moveThroughLoopCheck dir (Just arr) | nextCell == (Just Wall) = moveThroughLoopCheck (nextDir dir) (Just arr)
                    | nextCell == Nothing = False
                    | isLoop nextCell n = True
                    | isVisited nextCell = moveThroughLoopCheck dir (Just (sameLoc newArr))
                    | otherwise = moveThroughLoopCheck dir (Just (upLoc newArr)) where
                        nextCell = peekXY dir arr
                        Visited n = currCell arr
                        Just newArr = stepXY dir arr
                        upLoc = updateLoc (const (Visited (n+1)))
                        sameLoc = updateLoc (const (Visited n))

moveThroughObst :: (Int, Int) -> MoveArr Cell -> [(Int, Int)]
moveThroughObst dir arr | nextCell == (Just Wall) = moveThroughObst (nextDir dir) arr
                    | nextCell == Nothing = []
                    | (isVisited nextCell) && (moveThroughLoopCheck (nextDir dir) updPeekDir) = (locCoord newArr) : moveThroughObst dir (sameLoc newArr)
                    | isVisited nextCell = moveThroughObst dir (sameLoc newArr)
                    | moveThroughLoopCheck (nextDir dir) (updPeekDir) = (locCoord newArr) : moveThroughObst dir (upLoc newArr)
                    | otherwise = moveThroughObst dir (upLoc newArr) where
                        nextCell = peekXY dir arr
                        Visited n = currCell arr
                        Just newArr = stepXY dir arr
                        upLoc = updateLoc (const (Visited (n+1)))
                        sameLoc = updateLoc (const (Visited n))
                        updPeekDir = updatePeekXY dir (const Wall) arr

stage2 :: ParsedType -> Maybe Int
stage2 = fmap (length . nub . (moveThroughObst (0,-1))) . setUpArr

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some (some parseSpace <* spaces) <* eof

parseSpace :: Parser Cell
parseSpace = Wall <$ char '#'
         <|> Unseen <$ char '.'
         <|> (Visited 1) <$ char '^'