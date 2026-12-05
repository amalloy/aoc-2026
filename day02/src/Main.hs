{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Control.Arrow ((&&&))
import Data.List (unfoldr)
import Data.Maybe (mapMaybe)

data Color = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Eq, Enum, Show)

type Input = [Color]

data Progress = Progress {instructions, board :: [Color]}

step :: Progress -> Maybe (Color, Progress)
step (Progress [] _) = Nothing
step (Progress instrs@(goal:more) (_:(bs@(next:_)))) = Just $ (next, Progress instrs' bs)
  where instrs' | next == goal = more
                | otherwise = instrs

part1 :: Input -> Int
part1 instrs = length $ unfoldr step (Progress instrs (cycle [Red ..]))

part2 :: Input -> ()
part2 = const ()

prepare :: String -> Input
prepare = mapMaybe color
  where color = \case
          'r' -> Just Red
          'o' -> Just Orange
          'y' -> Just Yellow
          'g' -> Just Green
          'b' -> Just Blue
          'v' -> Just Violet
          '\n' -> Nothing
          c -> error $ "Unexpected " ++ [c]

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
