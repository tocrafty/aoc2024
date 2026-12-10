module Main where

import Parser
import Control.Monad.ST
import Control.Applicative
import Control.Monad.State
import Data.Maybe
import qualified Data.HashTable.ST.Basic as H
import Control.Monad
import Data.IntMap.Strict as IM

main :: IO ()
main = do
  content <- readFile "aoc2026/input"
  let nums = fromJust $ evalStateT (runParser parseInput) (content)
  print $ product $ take 3 $ join $ fmap snd $ IM.toDescList $ byCount $ counts nums
  print $ product $ take 3 $ join $ fmap snd $ IM.toAscList $ byCount $ counts nums

parseInput :: Parser [Int]
parseInput = (:) <$> num <*> some (char '\n' *> num)

counts :: [Int] -> IM.IntMap Int
counts = IM.fromListWith (+) . fmap (,1)

byCount :: IM.IntMap Int -> IM.IntMap [Int]
byCount = IM.fromListWith (<>) . fmap (\(k,v) -> (v,[k])) . IM.toList

count :: [Int] -> ST s (H.HashTable s Int Int)
count xs = do
  ht <- H.new
  forM_ xs $ \x -> do
    H.mutate ht x $ (,()) . Just . maybe 1 (+1)
  return ht
