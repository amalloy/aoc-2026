{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Debug.Trace

import Control.Arrow ((&&&))
import Data.Char (isUpperCase)
import Data.Either (isLeft)
import qualified Data.Map.Lazy as M
import qualified Data.Map.Strict as SM
import Data.Maybe (fromMaybe, mapMaybe, listToMaybe)

import Text.Regex.Applicative ((=~), psym, some, asum)
import Text.Regex.Applicative.Common (signed, decimal)

type Coord = (Int, Int)
type Location = String
data Direction = At Coord | Coord `From` Location | Between Location Location deriving (Eq, Show)
data Description = Description Location Direction deriving Show
data Method = Simple Direction
            | StepTwice Location Location
            deriving (Eq, Show)

type Input = [Description]

plus :: Coord -> Coord -> Coord
plus (x, y) (dx, dy) = (x + dx, y + dy)
minus :: Coord -> Coord -> Coord
minus (x, y) (dx, dy) = (x - dx, y - dy)

between, unbetween :: Coord -> Coord -> Coord
between (x1, y1) (x2, y2) = (avg x1 x2, avg y1 y2)
  where avg a b = (a + b) `div` 2
unbetween b c = c `plus` c `minus` b
-- when c is between a and b
-- c = (a + b) / 2
-- 2c = a + b
-- a = 2c - b
-- b = 2c - a

part1 :: Input -> Coord
part1 descs = m M.! "SHOVEL"
  where m = M.fromList $ do
          Description k v <- descs
          pure (k, case v of
                     At c -> c
                     c `From` loc -> plus c (get loc)
                     Between a b -> between (get a) (get b))
        get = (m M.!)

fixPoint :: Eq a => (a -> a) -> a -> a
fixPoint f x | x' == x = x
             | otherwise = fixPoint f x'
  where x' = trace "stepping" $ f x

--part2 :: Input -> Either Coord [Method]
part2 descs = finalMap -- M.! "X"
  where finalMap :: SM.Map Location (Either Coord [Method])
        finalMap = fixPoint enhance . fmap Right . SM.fromListWith (++) $ do
          Description k v <- descs
          [(k, [Simple v])] ++ case v of
            At _ -> []
            c `From` p -> [(p, [Simple $ ((0, 0) `minus` c) `From` k])]
            Between a b -> [ (a, [StepTwice b k])
                           , (b, [StepTwice a k])
                           ]
        enhance m = fmap solve m
          where solve (Left c) = Left c
                solve (Right methods) = case listToMaybe . mapMaybe follow $ methods of
                  Nothing -> Right methods
                  Just c -> Left c
                follow (Simple d) = case d of
                  At c -> traceShow d $ Just c
                  delta `From` p -> using [p] $ \[p'] -> traceShow d $ p' `plus` delta
                  Between a b -> using [a, b] $ \[a', b'] -> traceShow d $ between a' b'
                follow d@(StepTwice from to) = using [from, to] $ \[f, t] -> traceShow d $ unbetween f t
                using :: [Location] -> ([Coord] -> Coord) -> Maybe Coord
                using deps f = fmap f (traverse findNow deps)
                findNow :: Location -> Maybe Coord
                findNow p = case m SM.! p of
                  Left c -> Just c
                  _ -> Nothing

gettable :: SM.Map Location (Either Coord [Method]) -> [(Location, Method)]
gettable m = do
  (k, vs) <- SM.assocs m
  case vs of
    Left _ -> []
    Right methods -> do
      method <- methods
      case method of
        Simple (_ `From` p) | isLeft (m SM.! p) -> [(k, method)]
        Simple (Between a b) | all (isLeft . (m SM.!)) [a, b] -> [(k, method)]
        StepTwice a b | all (isLeft . (m SM.!)) [a, b] -> [(k, method)]
        _ -> []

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
