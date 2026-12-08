{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Arrow ((&&&))
import Data.Char (isUpperCase)
import qualified Data.Map.Lazy as M
import Data.Maybe (fromMaybe)

import Text.Regex.Applicative ((=~), psym, some, asum)
import Text.Regex.Applicative.Common (signed, decimal)

type Coord = (Int, Int)
type Location = String
data Direction = At Coord | Coord `From` Location | Between Location Location deriving Show
data Description = Description Location Direction deriving Show

type Input = [Description]

part1 :: Input -> Coord
part1 descs = m M.! "SHOVEL"
  where m = M.fromList $ do
          Description k v <- descs
          pure (k, case v of
                     At c -> c
                     c `From` loc -> move c (get loc)
                     Between a b -> between (get a) (get b))
        get = (m M.!)
        move (dx, dy) (x, y) = (x + dx, y + dy)
        between (x1, y1) (x2, y2) = (avg x1 x2, avg y1 y2)
        avg a b = (a + b) `div` 2

part2 :: Input -> ()
part2 = const ()

prepare :: String -> Input
prepare = fromMaybe (error "no parse") . (=~ input)
  where input = some (description <* "\n")
        description = Description <$> (location <* " is ") <*> direction
        direction = asum
          [ at
          , from
          , between
          ]
        at = At <$> ("at " *> coord)
        from = From <$> (coord <* " from ") <*> location
        between = Between <$> ("between " *> location) <*> (" and " *> location)
        coord = (,) <$> (int <* ",") <*> int
        int = signed decimal
        location = some (psym isUpperCase)

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
