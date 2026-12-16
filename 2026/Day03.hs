module Day03 where

import AoC.Utils
import Control.Monad
import Data.Maybe
import Data.Ord
import Data.Set (Set)
import qualified Data.Set as S
import Debug.Trace

data Coord = Coord Int Int deriving (Eq, Show, Ord)

getTrees :: [[Char]] -> [Coord]
getTrees ts = catMaybes $ do
  (rows, y) <- zip ts [0 ..]
  (c, x) <- zip rows [0 ..]
  if (c == '#')
    then pure $ Just (Coord x y)
    else pure $ Nothing

check :: Coord -> Set Coord -> Int -> Bool
check (Coord x y) cs dist = all (`elem` cs) corners
 where
  corners =
    [ Coord (x + dist) y
    , Coord x (y + dist)
    , Coord (x + dist) (y + dist)
    ]

f :: Set Coord -> Int -> Coord -> Int
f cs size c@(Coord x y) = length $ filter id $ fmap (check c cs) [1 .. size - (max x y)]

main :: IO ()
main = do
  input <- readInputList
  let ts = getTrees input
  let size = length input
  print size
  print $ sum $ fmap (f (S.fromList ts) size) ts
