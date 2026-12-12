{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Algorithm.Search (aStar)
import Control.Arrow ((&&&))
import Control.Monad (guard)
import Data.Foldable (toList)
import Data.List.Split (splitOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

data Cell = Floor | Wall deriving (Eq, Ord, Show, Enum)
type Coord = (Int, Int)
type Grid = M.Map Coord Cell
data Maze = Maze {grid :: Grid, shelters, robots :: S.Set Coord} deriving Show

type Input = [Maze]

directions :: [Coord]
directions = [(1, 0), (-1, 0), (0, 1), (0, -1)]

plus :: Coord -> Coord -> Coord
plus (x, y) (dx, dy) = (x + dx, y + dy)

dist1 :: Num a => a -> a -> a
dist1 x y = abs (y - x)

dist2 :: Num a => (a, a) -> (a, a) -> a
dist2 (y, x) (y', x') = dist1 y y' + dist1 x x'

part1 :: Input -> Maybe Int
part1 mazes = product <$> traverse solve mazes
  where solve :: Maze -> Maybe Int
        solve (Maze g ss rs) = fmap sum . sequenceA $ do
          (s, r) <- zip (toList ss) (toList rs)
          pure $ fst <$> aStar (nexts g) (const (const 1)) (dist2 s) (== s) r
        nexts :: Grid -> (Coord -> [Coord])
        nexts g r = do
          delta <- directions
          let r' = r `plus` delta
          guard $ M.lookup r' g == Just Floor
          pure $ r'

part2 :: Input -> Maybe Int
part2 mazes = product <$> traverse solve mazes
  where solve :: Maze -> Maybe Int
        solve (Maze g ss rs) = fst <$> aStar (nexts g) (const (const 1)) (h ss) (== ss) rs
        nexts :: Grid -> (S.Set Coord -> [S.Set Coord])
        nexts g rs = do
          delta <- directions
          pure . S.fromList $ do
            r <- toList rs
            let r' = r `plus` delta
            pure $ if M.lookup r' g == Just Floor
              then r'
              else r
        h ss rs = maximum $ do
          r <- toList rs
          pure . minimum $ do
            s <- toList ss
            pure $ dist2 r s

prepare :: String -> Input
prepare = map maze . splitOn [""] . lines
  where maze rows = Maze (M.fromList g) s r
          where (g, s, r) = mconcat $ do
                  (y, row) <- zip [0..] rows
                  (x, c) <- zip [0..] row
                  let pos = (y, x)
                      emit cell = [(pos, cell)]
                  pure $ case c of
                    '@' -> (emit Floor, S.empty, S.singleton pos)
                    'S' -> (emit Floor, S.singleton pos, S.empty)
                    '.' -> (emit Floor, S.empty, S.empty)
                    '#' -> (emit Wall, S.empty, S.empty)
                    unexpected -> error [unexpected]

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
