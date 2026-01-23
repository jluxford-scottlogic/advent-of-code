import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type ParsedType = [([Dmg],[Int])]

data Dmg = Unknown | Operational | Broken
    deriving (Show, Eq)

checkDmgsMemo :: Bool -> [Dmg] -> [Int] -> (Bool -> [Dmg] -> [Int] -> Maybe Int) -> Int
checkDmgsMemo _ [] [] f = 1
checkDmgsMemo _ [] [0] f = 1
checkDmgsMemo _ [] (n:ns) f = 0
checkDmgsMemo _ (Operational:xs) [] f = checkDmgsMemo False xs [] f
checkDmgsMemo _ (Broken:xs) [] f = 0
checkDmgsMemo _ (Unknown:xs) [] f = checkDmgsMemo False xs [] f
checkDmgsMemo True (Operational:xs) (0:ns) f = mplus mem (checkDmgsMemo False xs ns g) where
    mem = (f False xs ns)
    g True (Operational:xs) (0:ns) = mem
    g b xs ns = f b xs ns
checkDmgsMemo True (Operational:xs) (n:ns) f = 0
checkDmgsMemo False (Operational:xs) (n:ns) f = mplus mem (checkDmgsMemo False xs (n:ns) g) where
    mem = (f False xs (n:ns))
    g False (Operational:xs) (n:ns) = mem
    g b xs ns = f b xs ns
checkDmgsMemo True (Broken:xs) (0:ns) f = 0
checkDmgsMemo _ (Broken:xs) (n:ns) f = checkDmgsMemo True xs ((n-1):ns) where
    mem = (f False xs ns)
    g True (Operational:xs) (0:ns) = mem
    g b xs ns = f b xs ns
checkDmgsMemo True (Unknown:xs) (0:ns) f = checkDmgsMemo False xs ns f where
    mem = (f False xs ns)
    g True (Operational:xs) (0:ns) = mem
    g b xs ns = f b xs ns
checkDmgsMemo True (Unknown:xs) (n:ns) f = checkDmgsMemo True xs ((n-1):ns) f where
    mem = (f False xs ns)
    g True (Operational:xs) (0:ns) = mem
    g b xs ns = f b xs ns
checkDmgsMemo False (Unknown:xs) (n:ns) f = checkDmgsMemo True xs ((n-1):ns) f + checkDmgsMemo False xs (n:ns) f where
    mem = (f False xs ns)
    g True (Operational:xs) (0:ns) = mem
    g b xs ns = f b xs ns

buildDmgsMemo :: [Dmg] -> [Int] -> Map ([Dmg], [Int]) [Dmg]
buildDmgsMemo ()


allEq :: Eq a => a -> [a] -> Bool
allEq _ [] = True
allEq a (b:bs) = a == b && allEq a bs

stage1 :: ParsedType -> Int
stage1 = sum . fmap (stage1Helper) where
    stage1Helper :: ([Dmg], [Int]) -> Int
    stage1Helper (dmgs, ns) = checkDmgsMemo False dmgs ns (\_ -> \_ -> \_ -> Nothing)

unfoldDmg :: Int -> ([Dmg], [Int]) -> ([Dmg], [Int])
unfoldDmg 0 (ds, ns) = (ds, ns)
unfoldDmg n (ds, ns) = (ds ++ (Unknown : ds'), ns ++ ns') where
    (ds', ns') = unfoldDmg (n - 1) (ds, ns)

stage2 :: ParsedType -> Int
stage2 = stage1 . (fmap (unfoldDmg 4))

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

parseLine :: Parser ([Dmg], [Int])
parseLine = (,) <$> some parseDmg <* space <*> some (parseNum <* (many (char ',')))

parseDmg :: Parser Dmg
parseDmg = Unknown <$ char '?'
       <|> Operational <$ char '.'
       <|> Broken <$ char '#'

parseNum :: Parser Int
parseNum = read <$> (some (oneOf ['0'..'9']))