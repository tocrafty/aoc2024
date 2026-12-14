{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import qualified Data.Array.ST as A
import qualified Data.HashTable.ST.Basic as HT
import qualified Data.HashMap.Strict as H
import qualified Data.HashTable.Class as HTC
import Control.Monad.ST
import Control.Monad
import Control.Monad.Trans.Maybe
import Control.Monad.Trans.Class
import Data.Maybe
import Data.List
import Parser
import Control.Applicative
import Control.Monad.State
import Debug.Trace

main :: IO ()
main = do
  content <- readFile "aoc2026/input"
  let
    inputs = fromJust $ evalStateT (runParser parseInput) content
    pairInput (l, ls) = fmap (l,) ls ++ fmap (,l) ls
    pairs = concat $ fmap pairInput inputs
    conns = runST $ do
      ht <- HT.new
      sequence_ $ uncurry (HT.mutate ht) <$> ((\(x,y) -> (x, \mxs -> maybe (Just [y], ()) (\xs -> if y `elem` xs then (Just xs, ()) else (Just $ y:xs, ())) mxs ) ) <$> pairs)
      l <- HTC.toList ht
      return $ H.fromList l
    width = round $ sqrt $ fromIntegral $ length conns
  print $ runST $ do
    a <- A.newArray ((0,0), (width-1, width-1)) 0
    fillGrids conns a
    mid <- A.readArray a (width `div` 2, width `div` 2)
    assocs <- A.getAssocs a
    return (mid, filter ((`elem` [1,2,3,2026]). snd) assocs)

parseInput :: Parser [(Int, [Int])]
parseInput = (:) <$> parseLine <*> (many $ char '\n' *> parseLine) <* eof
 where
  parseLine :: Parser (Int, [Int])
  parseLine = do
    k <- num
    char '-'
    v1 <- num
    vs <- many $ char ',' *> num
    return (k, v1:vs)

type Grid = Int

fillGrids :: forall s. H.HashMap Int [Int] -> A.STUArray s (Int, Int) Grid -> ST s ()
fillGrids conns grids = do
  let (l, [x,y]) = fromJust $ find ((== 2) . length . snd) $ H.toList conns
  A.writeArray grids (0,0) l
  A.writeArray grids (0,1) x
  A.writeArray grids (1,0) y
  foldr step (return ()) $ fillN <$> [2..]
 where
  step ma rest = ma >>= maybe (return ()) (const rest)
  fillN :: Int -> ST s (Maybe ())
  fillN n = runMaybeT $ do
    bounds <- lift $ A.getBounds grids
    let poses = filter (A.inRange bounds) [(x, n-x) | x <- [0..n]]
    guard $ length poses > 0
    _ <- lift $ sequence_ $ fill <$> filter (\(x,y) -> x /= 0 && y /= 0) poses
    _ <- lift $ sequence_ $ fill <$> filter (\(x,y) -> x == 0 || y == 0) poses
    return ()
   where
    fill :: (Int, Int) -> ST s ()
    fill (0, y) = do
      l <- A.readArray grids (0,y-1)
      l1 <- A.readArray grids (0,y-2)
      l2 <- A.readArray grids (1,y-1)
      let
        ls = fromJust $ H.lookup l conns
        l' = head $ filter (not . (`elem` [l1, l2])) ls
      A.writeArray grids (0,y) l'
    fill (x,0) = do
      l <- A.readArray grids (x-1,0)
      l1 <- A.readArray grids (x-2,0)
      l2 <- A.readArray grids (x-1,1)
      let
        ls = fromJust $ H.lookup l conns
        l' = head $ filter (not . (`elem` [l1, l2])) ls
      A.writeArray grids (x,0) l'
    fill (x,y) = do
      l1 <- A.readArray grids (x-1,y)
      l2 <- A.readArray grids (x,y-1)
      l3 <- A.readArray grids (x-1,y-1)
      let
        ls1 = fromJust $ H.lookup l1 conns
        ls2 = fromJust $ H.lookup l2 conns
        l = head $ filter (/= l3) $ intersect ls1 ls2
      A.writeArray grids (x,y) l
