module Main where

import Parser
import Control.Applicative
import Data.Char
import Data.Maybe
import Control.Monad.State
import Control.Monad
import qualified Data.HashSet as HS
import Debug.Trace

main :: IO ()
main = do
  contents <- readFile "aoc2026/input"
  let
    bs = fromJust $ evalStateT (runParser parseInput) contents
    permutations = [3, 2 .. 0] >>= (`replicateM` bs)
    ns = read . foldl press ['0'] <$> permutations
    hs = foldr HS.insert HS.empty ns
  print $ sum hs
  print $ sum $ execState (presses bs ['0']) HS.empty

presses :: [Button] -> N -> State (HS.HashSet Int) ()
presses bs n = sequence_ $ presses' <$> bs
 where
  presses' b = press' b n >>= maybe (return ()) (presses bs)

press' :: Button -> N -> State (HS.HashSet Int) (Maybe N)
press' b n = do
  hs <- get
  let n' = press n b
  if length n' > 4 then return Nothing else do
    let num = read n'
    if HS.member num hs then return Nothing else do
      put (HS.insert num hs)
      return $ Just n'

type N = [Char]

press :: N -> Button -> N
press ['0'] (Append n) = [n]
press xs (Append n) = xs ++ [n]
press xs (Multiple n) = show $ n * read xs
press xs (Divid n) = show $ read xs `div` n
press xs (Replace a b) = fmap (\x -> if x == a then b else x) xs
press xs Oct = let cs = fmap intToDigit $ oct $ read xs in if null cs then ['0'] else cs
 where
  oct 0 = []
  oct n = oct (n `div` 8) ++ [n `mod` 8]
press [_] Bksp = ['0']
press xs Bksp = init xs

data Button
  = Append Char
  | Multiple Int
  | Divid Int
  | Replace Char Char
  | Oct
  | Bksp
  deriving (Show)

parseInput :: Parser [Button]
parseInput = (:) <$> parseButton <*> many (char ' ' *> parseButton)
 where
  parseButton = char '[' *> asum
    [ fmap Replace (digitChar <* str "->") <*> digitChar
    , fmap Append digitChar
    , fmap Multiple $ char '*' *> num
    , fmap Divid $ char '/' *> num
    , Oct <$ str "oct"
    , Bksp <$ str "bksp"
    ] <* char ']'
  digitChar = expectChar isDigit