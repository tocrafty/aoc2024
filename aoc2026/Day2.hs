module Main where
import Parser
import Control.Applicative
import Data.Maybe
import Control.Monad.State
import qualified Data.EnumMap.Strict as EM


main :: IO ()
main = do
  content <- readFile "aoc2026/input"
  let p = fromJust $ evalStateT (runParser parseProgram) content
  print $ run p wayPoints
  print $ runLongest (EM.fromListWith (+) $ fmap (,1) p) wayPoints

runLongest :: EM.EnumMap WayPoint Int -> [WayPoint] -> Int
runLongest p (wp:wps) = if EM.foldl (+) 0 p == 0 then 0 else 1 + length lft + runLongest p' rht
 where
  useOne :: WayPoint -> Maybe (WayPoint, EM.EnumMap WayPoint Int)
  useOne wp = do
    n <- EM.lookup wp p
    if n > 0 then Just $ (wp, EM.adjust (subtract 1) wp p) else Nothing
  orderedWPs = take 6 $ dropWhile (/= wp) $ cycle [V, B .. R]
  (wp', p') = fromJust $ asum $ fmap useOne $ orderedWPs
  (lft, rht) = break (== wp') wps
runLongest _ _ = undefined

run :: [WayPoint] -> [WayPoint] -> Int
run [] _ = 0
run (p:ps) (_:wps) = let (lft, rht) = break (== p) wps in
  1 + length lft + run ps rht
run _ _ = undefined

wayPoints :: [WayPoint]
wayPoints = concat $ repeat [R,O,Y,G,B,V]

data WayPoint = R | O | Y | G | B | V deriving (Eq, Show, Enum)

parseProgram :: Parser [WayPoint]
parseProgram = some $ asum
  [ R <$ char 'r'
  , O <$ char 'o'
  , Y <$ char 'y'
  , G <$ char 'g'
  , B <$ char 'b'
  , V <$ char 'v'
  ]
