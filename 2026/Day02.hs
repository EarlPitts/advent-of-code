module Day02 where

import AoC.Utils
import Control.Monad
import Data.List
import Data.Map hiding (delete)
import Data.Ord

part1 :: String -> Int
part1 str = sum $ fmap ((!) distances) (steps $ "r" <> str)

part2 :: String -> Int
part2 str = sum $ fmap ((!) distances) (steps $ rearrange $ "r" <> str)

rearrange :: String -> String
rearrange [] = []
rearrange [c] = [c]
rearrange (c : cs) = c : rearrange (biggest : delete biggest cs)
 where
  (biggest, _) = last $ sortOn snd dists
  dists = [(c', distances ! [c, c']) | c' <- cs]

steps :: String -> [String]
steps [] = []
steps [_] = []
steps (c : c' : cs) = [c, c'] : steps (c' : cs)

ord = zip ['r', 'o', 'y', 'g', 'b', 'v'] [1 ..]

dist :: Int -> Int -> Int
dist x y =
  if x < y
    then y - x
    else
      if x == y
        then 6
        else 6 - x + y

distances :: Map String Int
distances = fromList $ do
  (c, i) <- ord
  (c', i') <- ord
  pure ([c, c'], dist i i')

main :: IO ()
main = do
  input <- fmap (delete '\n') readInput
  print $ part1 input
  print $ part2 input
