import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type Coord = (Int, Int)
type ParsedType = [((Coord, Coord), Coord)]

cplus :: Coord -> Coord -> Coord
cplus (a, b) (c, d) = (a + c, d + b)

cprize :: Coord -> Coord -> Bool
cprize (px, py) (x, y) = px == x && py == y

ccomp :: Coord -> Coord -> Bool
ccomp (px, py) (x, y) = px < x || py < y

makeBRow :: Coord -> Coord -> [Coord] -> [Coord]
makeBRow b p (c:cs) | ccomp p c = reverse cs
                    | otherwise = makeBRow b p (cplus b c : c : cs)

enhanceARow :: Coord -> Coord -> [Coord] -> [Coord]
enhanceARow a p [] = []
enhanceARow a p (c:cs) | ccomp p c' = []
                       | otherwise = c' : (enhanceARow a p cs) where c' = cplus a c

stackRows :: ((Coord, Coord), Coord) -> [[Coord]] -> [[Coord]]
stackRows ((a, b), p) [] = stackRows ((a, b), p) [(makeBRow b p [(0,0)])]
stackRows _ ([]:css) = reverse css
stackRows ((a, b), p) (cs:css) = stackRows ((a, b), p) ((enhanceARow a p cs) : cs : css)

checkRow :: Coord -> [Coord] -> Maybe Int -> Maybe Int
checkRow _ [] = const Nothing
checkRow p (c:cs) | cprize p c = id
                  | otherwise = fmap (+1) . (checkRow p cs)

checkRows :: Coord -> [[Coord]] -> Maybe Int -> Maybe Int
checkRows p [cs] v = checkRow p cs v
checkRows p (cs:css) v = minJust (checkRow p cs v) (checkRows p css (fmap (+3) v))

minJust :: Maybe Int -> Maybe Int -> Maybe Int
minJust Nothing a = a
minJust a Nothing = a
minJust (Just a) (Just b) = Just (min a b)

tokenCost :: ((Coord, Coord), Coord) -> Int
tokenCost m@(_,p) = extract minValue where
    stackedRows = stackRows m []
    minValue = checkRows p stackedRows (Just 0)

extract :: Maybe Int -> Int
extract Nothing = 0
extract (Just v) = v

stage1 :: ParsedType -> Int
stage1 = sum . (fmap tokenCost)

incPrize :: Int -> ((Coord, Coord), Coord) -> ((Coord, Coord), Coord)
incPrize n ((a,b), (px, py)) = ((a,b), (px + n, py + n)) 

stage2 :: ParsedType -> Int
stage2 = sum . (fmap (tokenCost . (incPrize 10000000000000)))

runOnInput :: (a -> b) ->  IO (Either ParseError a) -> IO (Either ParseError b)
runOnInput = fmap . fmap

parsedFile :: String -> IO (Either ParseError ParsedType)
parsedFile f = parseFromFile usedParser f

parsedTest :: IO (Either ParseError ParsedType)
parsedTest = parseFromFile usedParser "test.txt"

parsedInput :: IO (Either ParseError ParsedType)
parsedInput = parseFromFile usedParser "input.txt"

usedParser :: Parser ParsedType
usedParser = some (parseMachine <* many space) <* eof

parseMachine :: Parser ((Coord, Coord), Coord)
parseMachine = (,) <$> parseButtons <* spaces <*> parsePrize

parseButtons :: Parser (Coord, Coord)
parseButtons = (,) <$> (parseButton 'A') <* spaces <*> (parseButton 'B')

parseButton :: Char -> Parser Coord
parseButton c = (,) <$ string "Button " <* string (c:": X+") <*> parseNum <* string ", Y+" <*> parseNum

parsePrize :: Parser Coord
parsePrize = (,) <$ string "Prize: X=" <*> parseNum <* string ", Y=" <*> parseNum

parseNum :: Parser Int
parseNum = read <$> (some (oneOf ['0'..'9']))