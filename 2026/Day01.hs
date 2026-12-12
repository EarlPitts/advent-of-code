module Day01 where

import AoC.Utils
import Control.Monad
import Data.List
import Data.Ord

part1 :: [Int] -> Int
part1 = product . fmap head . take 3 . sortOn (length . Down) . group . sort

part2 :: [Int] -> Int
part2 = product . fmap head . take 3 . sortOn length . group . sort

main :: IO ()
main = do
  input <- fmap read <$> readInputList
  print $ part1 input
  print $ part2 input
