module Main where

import Parser
import Control.Applicative
import Data.Maybe
import Control.Monad
import Control.Monad.State (evalStateT)

main :: IO ()
main = do
  content <- readFile "aoc2026/input"
  let inputs = fromJust $ evalStateT (runParser parseInput) content
  print $ sum $ minimumN <$> inputs
  print $ minimumN $ concat inputs

minimumN :: [BarCode] -> Int
minimumN bcs = (+1) $ length $ takeWhile not $ instruct . split bcs <$> [1..]

instruct :: [[BarCode]] -> Bool
instruct bcs = isJust $ foldr merge (Just $ take (length $ head bcs) (repeat Any)) bcs
 where
  merge :: [BarCode] -> Maybe [BarCode] -> Maybe [BarCode]
  merge _ Nothing = Nothing
  merge bcs (Just bcs') = sequence $ uncurry (#) <$> zip bcs bcs'

split :: [BarCode] -> Int -> [[BarCode]]
split bcs n
  | length bcs <= n = [take n $ bcs <> repeat Any]
  | otherwise = let (ns, tails) = splitAt n bcs in
    ns : split tails n

data BarCode = R | O | Y | G | B | V | Any deriving (Eq, Show)

infix 4 #
(#) :: BarCode -> BarCode -> Maybe BarCode
Any # b = Just b
b # Any = Just b
b1 # b2 = if b1 == b2 then Just b1 else Nothing


parseInput :: Parser [[BarCode]]
parseInput = do
  barCodes <- parseBarCodes
  others <- many $ char '\n' *> parseBarCodes
  return $ barCodes : others
 where
  parseBarCodes = some $ asum
    [ R <$ char 'r'
    , O <$ char 'o'
    , Y <$ char 'y'
    , G <$ char 'g'
    , B <$ char 'b'
    , V <$ char 'v'
    , Any <$ char '?'
    ]
