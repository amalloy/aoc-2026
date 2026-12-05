{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Control.Arrow ((&&&))
import Data.Foldable (foldMap')
import Data.List (unfoldr)
import Data.Maybe (mapMaybe)
import Data.Monoid (Sum(..))
import qualified Data.Set as S

data Color = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Eq, Ord, Enum, Show)

type Input = [Color]

data Progress = Progress {instructions, board :: [Color]}

step :: Progress -> Maybe (Color, Progress)
step (Progress [] _) = Nothing
step (Progress instrs@(goal:more) (_:(bs@(next:_)))) = Just $ (next, Progress instrs' bs)
  where instrs' | next == goal = more
                | otherwise = instrs

part1 :: Input -> Int
part1 instrs = length $ unfoldr step (Progress instrs (cycle [Red ..]))

part2 :: Input -> Int
part2 instrs = let (Sum numInstrs, presentColors) = foldMap' consider instrs
                   missing = (`S.notMember` presentColors)
                   postRedGapSize = length $ takeWhile missing [Orange ..]
               in 6 * numInstrs - (5 - postRedGapSize)
  where consider c = (Sum 1, S.singleton c)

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
