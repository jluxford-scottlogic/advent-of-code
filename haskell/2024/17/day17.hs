import Text.ParserCombinators.Parsec
import Control.Applicative (some)
import Data.Bits

type ParsedType = ((Int, Int, Int), [Int])

class Monad m => Output m where
    out :: [FullInstruction m a] -> (a -> Bool) -> (Int -> a -> Int) -> [Int] -> [Int] -> Int -> (m a) -> (m a)
    checkIfNoJmp :: (a -> Bool) -> m a -> Bool

data OutDisp a = Disp [Int] a
    deriving Show

instance Functor OutDisp where
    fmap f (Disp ns a) = Disp ns (f a)

instance Applicative OutDisp where
    pure a = Disp [] a
    (<*>) (Disp xs f) (Disp ys a) = Disp (xs ++ ys) (f a)

instance Monad OutDisp where
    (>>=) (Disp xs a) f = Disp (xs ++ ys) b where
        (Disp ys b) = f a

instance Output OutDisp where
    out ins g f ps is op (Disp os r) = runProg ins g f ps is (Disp (f op r : os) r )
    checkIfNoJmp f (Disp _ a) = f a

combo :: Int -> (Int, Int, Int) -> Int
combo n (a,b,c) | n < 4 = n
                | n == 4 = a
                | n == 5 = b
                | n == 6 = c

type Instruction m = Int -> (Int, Int, Int) -> m (Int, Int, Int)

dv :: Monad m => Char -> Instruction m
dv 'A' n r@(a,b,c) = return (shiftR a (combo n r), b, c)
dv 'B' n r@(a,b,c) = return (a, shiftR a (combo n r), c)
dv 'C' n r@(a,b,c) = return (a, b, shiftR a (combo n r))

bxl :: Monad m => Instruction m
bxl n (a,b,c) = return (a, xor n b, c)

bst :: Monad m => Instruction m
bst n r@(a,b,c) = return (a, 7 .&. (combo n r), c)

bxc :: Monad m => Instruction m
bxc _ (a,b,c) = return (a, xor b c, c)

jnz :: Output m => [FullInstruction m a] -> (a -> Bool) -> (Int -> a -> Int) -> [Int] -> [Int] -> Int -> m a -> m a
jnz ins g f ps is 0 = runProg ins g f ps is
jnz ins g f ps (_:is) n = jnz ins g f ps is (n - 1)

runProg :: Output m => [FullInstruction m a] -> (a -> Bool) -> (Int -> a -> Int) -> [Int] -> [Int] -> (m a) -> (m a)
runProg ins _ _ _ [] r = r
runProg ins g f ps (3:op:is) r | checkIfNoJmp g r = runProg ins g f ps is r
                               | otherwise = jnz ins g f ps ps op r
runProg ins g f ps (5:op:is) r = out ins g f ps is op r
runProg ins g f ps (n:op:is) r = runProg ins g f ps is ((ins !! n) ps is op r)

type FullInstruction m a = [Int] -> [Int] -> Int -> (m a) -> (m a)

runOp :: Output m => (Int -> (Int, Int, Int) -> m (Int, Int, Int)) -> [Int] -> [Int] -> Int -> m (Int, Int, Int) -> m (Int, Int, Int)
runOp ins ps is op r = r >>= (ins op)

instrSet = fmap (runOp) [
        dv 'A',
        bxl,
        bst,
        undefined,
        bxc,
        undefined,
        dv 'B',
        dv 'C'
    ]

instrSet2 = fmap (runOp) [
        dv 'A',
        bxl,
        bst,
        undefined,
        bxc,
        undefined,
        dv 'B',
        dv 'C'
    ]

dispListInt :: [Int] -> String
dispListInt [] = "-"
dispListInt [i] = show i
dispListInt (i:is) = show i ++ ',':(dispListInt is)

dispOutDisp :: OutDisp a -> String
dispOutDisp (Disp os _) = dispListInt (reverse os)

stage1Run :: ParsedType -> OutDisp (Int, Int, Int)
stage1Run (r, ps) = (runProg instrSet (\(a,b,c) -> a == 0) (\a -> \b -> (7 .&. (combo a b))) ps ps (Disp [] r))

stage1 :: ParsedType -> String
stage1 = dispOutDisp . stage1Run

data MatchDisp a = Match Bool [Int] a
    deriving Show

instance Functor MatchDisp where
    fmap f (Match b ns a) = Match b ns (f a)

instance Applicative MatchDisp where
    pure a = Match True [] a
    (<*>) (Match b1 xs f) (Match b2 ys a) = Match (b1 && b2) (ys ++ xs) (f a)

instance Monad MatchDisp where
    (>>=) (Match b1 xs a) f = Match (b1 && b2) (ys ++ xs) b where
        (Match b2 ys b) = f a

instance Output MatchDisp where
    out ins g f ps is op (Match True [] r) = Match False [] r
    out ins g f ps is op (Match True (o:os) r) = runProg ins g f ps is (Match (f op r == o) os r )
    out ins g f ps is op (Match False os r) = Match False os r
    checkIfNoJmp f (Match _ _ a) = f a

matchIsTrue :: MatchDisp a -> Bool
matchIsTrue (Match b ns _) = b && ns == []

stage2Run :: Int -> ParsedType -> MatchDisp (Int, Int, Int)
stage2Run v ((_,b,c), ps) = (runProg instrSet2 (\(a,_,_) -> a == 0) (\x -> \y -> (7 .&. (combo x y))) ps ps (Match True ps (v,b,c)))

stage2 :: ParsedType -> Int
stage2 inp = head [x | x <- [1..], (matchIsTrue (stage2Run x inp))]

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
usedParser = (,) <$> parseRegs <*> parseProg <* eof

parseRegs :: Parser (Int, Int, Int)
parseRegs = (,,) <$> parseReg 'A' <*> parseReg 'B' <*> parseReg 'C'

parseReg :: Char -> Parser Int
parseReg c = string "Register " *> string (c:": ") *> parseNum <* spaces

parseProg :: Parser [Int]
parseProg = string "Program: " *> some (parseNum <* (many (string ",")))

parseNum :: Parser Int
parseNum = read <$> (some (oneOf ['0'..'9']))