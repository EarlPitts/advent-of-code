module Day05 where

import AoC.Utils
import Control.Monad
import Data.List
import Text.Parsec hiding (State)
import Text.Parsec.String

data Stmt
  = Append Int
  | Multiply Int
  | Divide Int
  | Subst Int Int
  | Oct
  | Del
  deriving (Show)

type Program = [Stmt]

type State = Int

p :: Parser [Stmt]
p =
  sepEndBy
    ( choice $
        (try . pBrackets)
          <$> [ pAppend
              , pMultiply
              , pDivide
              , pSubst
              , pOct
              , pDel
              ]
    )
    space

pBrackets :: Parser a -> Parser a
pBrackets = between (char '[') (char ']')

pAppend :: Parser Stmt
pAppend = Append <$> pNum

pMultiply :: Parser Stmt
pMultiply = Multiply <$> (char '*' *> pNum)

pDivide :: Parser Stmt
pDivide = Divide <$> (char '/' *> pNum)

pSubst :: Parser Stmt
pSubst = do
  old <- pNum
  string "->"
  new <- pNum
  pure (Subst old new)

pOct :: Parser Stmt
pOct = const Oct <$> (string "oct")

pDel :: Parser Stmt
pDel = const Del <$> (string "bksp")

pNum :: Parser Int
pNum = fmap (read . singleton) digit

eval :: Stmt -> State -> State
eval = \case
  Append i -> \s -> if s == 0 then i else s * 10 + i
  Multiply i -> (*) i
  Divide i -> (`div` i)
  Subst old new -> byDigits (map (\n -> if n == old then new else n))
  Oct -> toOctal
  Del -> byDigits (\ns -> if length ns == 1 then [0] else init ns)

exec :: Program -> Int
exec = foldl (flip eval) 0

byDigits :: ([Int] -> [Int]) -> Int -> Int
byDigits f = num . f . digits

digits :: Int -> [Int]
digits n
  | n < 10 = [n]
  | otherwise =
      let (rem, last) = divMod n 10
       in digits rem <> [last]

num :: [Int] -> Int
num [n] = n
num n = last n + 10 * num (init n)

toOctal :: Int -> Int
toOctal n
  | n < 8 = n
  | otherwise =
      let (x, rem) = divMod n 8
       in 10 * toOctal x + rem

main :: IO ()
main = do
  input <- readInput
  let (Right prog) = parse p "" input
  let progs = concatMap (`replicateM` prog) [0 .. 3]
  print $ sum $ nub $ fmap exec progs
