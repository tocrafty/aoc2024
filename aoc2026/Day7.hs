{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE GeneralisedNewtypeDeriving #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
module Main where

import GHC.TypeLits
import Parser
import Control.Monad.Reader
import Data.Maybe
import Control.Applicative
import Control.Monad.State
import qualified Data.HashTable.ST.Basic as HT
import Control.Monad.ST
import Control.Monad.Trans.Maybe
import Control.Monad.Primitive
import Debug.Trace
import Data.String
import Data.Ord
import Data.Hashable
import Data.Monoid
import qualified Data.Map.Strict as M
import Control.Arrow

main :: IO ()
main = do
  content <- readFile "aoc2026/input"
  let
    input = fromJust $ evalStateT (runParser parseInput) content
    solve :: forall inf. KnownSymbol inf => Maybe Pos
    solve = runST $ HT.new >>= runReaderT (runMaybeT $ asum (eval . toEq @inf <$> input))
  print $ solve @"SHOVEL"
  print $ solve @"X"

data Equation inf = Eq (M.Map (Loc inf) Rational, Pos) deriving Show

(^*) :: Equation inf -> Rational -> Equation inf
_ ^* 0 = Eq (M.empty, (mempty, mempty))
Eq (m, c) ^* r = Eq (M.map (r*) m, posMul c r)

instance KnownSymbol inf => Semigroup (Equation inf) where
  Eq (m1, c1) <> Eq (m2, c2) = Eq (M.filter (/= 0) $ M.unionWith (+) m1 m2, c1<>c2)

instance KnownSymbol inf => Monoid (Equation inf) where
  mempty = Eq mempty

newtype Loc (inf :: Symbol) = Loc String deriving (Show, Eq, IsString, Hashable)

instance KnownSymbol inf => Ord (Loc inf) where
  compare = comparing isInf <> comparing value
   where
    isInf loc@(Loc c) = c == symbolVal loc
    value (Loc c) = c

type Pos = (Sum Rational, Sum Rational)

posMul :: Pos -> Rational -> Pos
posMul (r1, r2) r = (r1 * Sum r, r2 * Sum r)

toEq :: KnownSymbol inf => Instruction -> Equation inf
toEq (At loc pos) = Eq (M.singleton (Loc loc) (-1), pos)
toEq (From loc1 pos loc2) = Eq (M.fromList [(Loc loc1, -1), (Loc loc2, 1)], pos)
toEq (Between loc1 loc2 loc3) = Eq (M.fromList [(Loc loc1, -1), (Loc loc2, 1/2), (Loc loc3, 1/2)], (0,0))

data Instruction =
  At String Pos |
  From String Pos String |
  Between String String String
  deriving Show

eval :: KnownSymbol inf => Equation inf -> MaybeT (ReaderT (HT.HashTable s (Loc inf) (Equation inf)) (ST s)) Pos
eval (Eq (m, c)) = case M.minViewWithKey m of
  Nothing -> empty
  Just ((loc, co), rest)
    | loc == Loc (symbolVal loc) -> pure $ posMul c (-1/co)
    | otherwise -> do
      eqs <- ask
      let eq = Eq (rest, c)
      eq' <- MaybeT $ stToPrim $ HT.mutate eqs loc $ \old -> (old <|> Just (eq ^* (-1/co)), old)
      eval (eq <> eq' ^* co)

parseInput :: Parser [Instruction]
parseInput = (:) <$> parseInstr <*> many (char '\n' *> parseInstr)
 where
  parseInstr = do
    loc <- word
    asum
      [ Between loc <$> (str " is between " *> word <* str " and ") <*> word
      , At loc <$> (str " is at " *> parsePos)
      , From loc <$> (str " is " *> parseDelta <* str " from ") <*> word
      ]
  parsePos = (,) <$> num <*> (char ',' *> num)
  parseDelta = let pnNum = asum [(0-) <$ char '-', id <$ char '+'] <*> num in
    (,) <$> pnNum <*> (char ',' *> pnNum)

