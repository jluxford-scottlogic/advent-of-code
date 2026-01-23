import Text.ParserCombinators.Parsec
import Control.Applicative (some)

type ParsedType = [(String, [String])]

valueOf :: Eq a => a -> [(a, b)] -> b
valueOf key ((s,i):vs) | key == s = i
                       | otherwise = valueOf key vs

elemOf :: Eq a => a -> [(a, b)] -> Bool
elemOf key [] = False
elemOf key ((s,_):vs) = key == s || elemOf key vs

addRoute :: (String -> a -> a) -> [(String, a)] -> (String, [Either String a]) -> (String, [Either String a])
addRoute f vs (s, []) = (s, [])
addRoute f vs (s, (Right int):routes) = fmap ((Right int):) (addRoute f vs (s, routes))
addRoute f vs (s, (Left str):routes) | elemOf str vs = fmap ((Right (f str (valueOf str vs))):) (addRoute f vs (s, routes))
                                     | otherwise = fmap ((Left str):) (addRoute f vs (s, routes))

onlyRights :: (s, [Either a b]) -> Bool
onlyRights (s, []) = True
onlyRights (s, (Left _):routes) = False
onlyRights (s, (Right _):routes) = onlyRights (s, routes)

anyLefts :: (s, [Either a b]) -> Bool
anyLefts (s, []) = False
anyLefts (s, (Left _):routes) = True
anyLefts (s, (Right _):routes) = anyLefts (s, routes)

sumTogether :: a -> (a -> a -> a) -> (String, [Either String a]) -> (String, a)
sumTogether base f (s, []) = (s, base)
sumTogether base f (s, (Right i):routes) = fmap (f i) (sumTogether base f (s, routes))

genericRoutes :: String -> a -> (String -> a -> a) -> (a -> a -> a) -> [(String, a)] -> [(String, [Either String a])] -> a
genericRoutes end base f g vs ks | elemOf end vs = valueOf end vs
                   | otherwise = genericRoutes end base f g noEnding endings where
    addRoutes = map (addRoute f vs) ks
    noEnding = fmap (sumTogether base g) (filter onlyRights addRoutes)
    endings = filter anyLefts addRoutes

stage1 :: ParsedType -> Int
stage1 = genericRoutes "you" 0 (\_ -> id) (+) [("out", 1)] . (fmap (fmap (fmap Left)))

sumQuads :: (Int, Int, Int, Int) -> (Int, Int, Int, Int) -> (Int, Int, Int, Int)
sumQuads (a, b, c, d) (e, f, g, h) = (a + e, b + f, c + g, d + h)

shiftQuads :: String -> (Int, Int, Int, Int) -> (Int, Int, Int, Int)
shiftQuads "dac" (a, b, c, d) = (0, a + b, 0, c + d)
shiftQuads "fft" (a, b, c, d) = (0, 0, a + c, b + d)
shiftQuads _ (a, b, c, d) = (a, b, c, d)

lastTuple :: (a, a, a, a) -> a
lastTuple (_, _, _, a) = a

stage2 :: ParsedType -> Int
stage2 = lastTuple . genericRoutes "svr" (0, 0, 0, 0) shiftQuads sumQuads [("out", (1, 0, 0, 0))] . (fmap (fmap (fmap Left)))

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

parseLine :: Parser (String, [String])
parseLine = (,) <$> parseKey <* char ':' <*> some (char ' ' *> parseKey)

parseKey :: Parser String
parseKey = some (oneOf ['a'..'z'])