{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Control.Arrow ((&&&))
import qualified Data.Map.Strict as M

data Trace = Vertical | Horizontal | F | Seven | L | J
  deriving (Show, Eq, Enum, Bounded)
data Cell = Obstruction | Damaged | Known Trace
  deriving (Show, Eq)

data Connectedness = Connected | Blocked
  deriving (Show, Eq, Enum, Bounded)
type Constraint = Maybe Connectedness

data Pair a = Pair a a
  deriving (Eq, Ord, Show, Foldable, Functor)
type Coord = Pair Int
type Delta a = a

type Board = M.Map Coord Cell
type Input = Board

north, south, east, west :: Delta Coord
north = Pair (-1) 0
south = Pair 1 0
east = Pair 0 1
west = Pair 0 (-1)
connections :: Trace -> Pair (Delta Coord)
connections = \case
  Vertical -> Pair north south
  Horizontal -> Pair east west
  F -> Pair east south
  Seven -> Pair west south
  L -> Pair north east
  J -> Pair north west

part1 :: Input -> ()
part1 = const ()

part2 :: Input -> ()
part2 = const ()

prepare :: String -> Input
prepare s = M.fromList $ do
  (y, row) <- zip [0..] $ lines s
  (x, c) <- zip [0..] row
  pure (Pair y x, case c of
           '#' -> Obstruction
           '.' -> Damaged
           t -> Known $ case t of
             '|' -> Vertical
             '-' -> Horizontal
             'F' -> F
             '7' -> Seven
             'L' -> L
             'J' -> J
             x -> error [x])

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
