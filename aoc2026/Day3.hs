module Main where

import Parser
import Control.Monad
import Control.Applicative
import Control.Monad.State (evalStateT)
import Data.Maybe
import qualified Data.Array as A
import Debug.Trace

main :: IO ()
main = do
  content <- readFile "aoc2026/input"
  let mp' = fromJust $ evalStateT (runParser parseInput) content
  let mp = A.listArray ((1, 1), (length $ head mp', length mp')) $ concat mp'
  print $ countSquares mp
  print $ countSquares' mp

data Grid = Tree | Empty deriving (Eq, Show)

parseInput :: Parser [[Grid]]
parseInput = (:) <$> parseLine <*> (some $ char '\n' *> parseLine)
 where
  parseGrid = asum $
    [ Tree <$ char '#'
    , Empty <$ char '.'
    ]
  parseLine = some parseGrid

countSquares :: A.Array (Int, Int) Grid -> Int
countSquares mp = sum $ countSquresAt mp <$> A.indices mp

countSquresAt :: A.Array (Int, Int) Grid -> (Int, Int) -> Int
countSquresAt mp xy = length $ filter id $ takeJusts $ isSquare mp xy <$> [1..]

takeJusts :: [Maybe a] -> [a]
takeJusts = foldr (maybe (const []) (:)) [] 

isSquare :: A.Array (Int, Int) Grid -> (Int, Int) -> Int -> Maybe Bool
isSquare mp (x, y) w = inGrides mp [(x, y), (x+w, y), (x, y+w), (x+w, y+w)]

countSquares' :: A.Array (Int, Int) Grid -> Int
countSquares' mp = sum $ countSquresAt' mp <$> A.indices mp

countSquresAt' :: A.Array (Int, Int) Grid -> (Int, Int) -> Int
countSquresAt' mp xy = sum $ takeJusts $ countN <$> [1..]
 where
  squaresN n = fmap (addPair xy) <$> originsquares n
  countN n = case mapMaybe (inGrides mp) (squaresN n) of
    [] -> Nothing
    bs -> Just $ length $ filter id bs

type Square = [(Int, Int)]

inGrides :: A.Array (Int, Int) Grid -> Square -> Maybe Bool
inGrides mp s = fmap (all (== Tree)) $ sequence $ fmap (mp !?) s

originsquares :: Int -> [Square]
originsquares n = square <$> distances n
 where
  square (x, y) = [(0, 0), (x, y), (x+y, y-x), (y, -x)]
  distances n = zip [0 .. n] [n, n-1 .. 1]

addPair (a, b) (c, d) = (a+c, b+d)

infixl 9 !?
(!?) :: A.Ix i => A.Array i a -> i -> Maybe a
arr !? i
  | A.inRange (A.bounds arr) i = Just $ arr A.! i
  | otherwise = Nothing

