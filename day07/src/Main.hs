{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Debug.Trace
import Control.Arrow ((&&&))
import Control.Monad.Trans.State.Strict
import Data.Char (isUpperCase)
import qualified Data.Map.Lazy as M
import Data.Maybe (fromMaybe, catMaybes, listToMaybe)

import Text.Regex.Applicative ((=~), psym, some, asum)
import Text.Regex.Applicative.Common (signed, decimal)

type Coord = (Int, Int)
type Location = String
data Direction = At Coord | Coord `From` Location | Between Location Location deriving Show
data Description = Description Location Direction deriving Show

type Input = [Description]
newtype Graph = Graph (M.Map Location [State Graph (Maybe Coord)])

plus :: Coord -> Coord -> Coord
plus (x, y) (dx, dy) = (x + dx, y + dy)
minus :: Coord -> Coord -> Coord
minus (x, y) (dx, dy) = (x - dx, y - dy)

between :: Coord -> Coord -> Coord
between (x1, y1) (x2, y2) = (avg x1 x2, avg y1 y2)
avg :: Int -> Int -> Int
avg a b = (a + b) `div` 2

part1 :: Input -> Coord
part1 descs = m M.! "SHOVEL"
  where m = M.fromList $ do
          Description k v <- descs
          pure (k, case v of
                     At c -> c
                     c `From` loc -> plus c (get loc)
                     Between a b -> between (get a) (get b))
        get = (m M.!)

part2 :: Input -> Maybe Coord
part2 descs = evalState (resolve "X") (Graph m)
  where m = M.fromListWith (++) $ do
          Description k v <- descs
          case v of
            At c -> [(k, [pure (Just c)])]
            c `From` loc -> [ (k, [tryCompute k [loc] $ \[p] -> p `plus` c])
                            , (loc, [tryCompute loc [k] $ \[p] -> p `minus` c])
                            ]
            Between a b -> [ (k, [tryCompute k [a, b] $ \[a', b'] -> between a' b'])
                           , (a, [tryCompute a [k, b] $ \[k', b'] -> k' `plus` k' `minus` b'])
                           , (b, [tryCompute b [k, a] $ \[k', a'] -> k' `plus` k' `minus` a'])
                           ]

-- c is between a and b
-- c = (a + b) / 2
-- 2c = a + b
-- a = 2c - b
-- b = 2c - a

tryCompute :: Location -> [Location] -> ([Coord] -> Coord) -> State Graph (Maybe Coord)
tryCompute goal deps f = do
  traceM $ "Hoping to find " <> goal <> " via " <> show deps
  options <- forget goal
  sequenceA <$> traverse resolve deps >>= \case
    Nothing -> traceM ("missed " ++ goal) *> pure Nothing <* modify' (\(Graph g) -> Graph (M.insert goal options g))
    Just results -> do
      let c = f results
      traceM $ "found " ++ goal
      modify' (\(Graph g) -> Graph (M.insert goal [pure (Just c)] g))
      pure (Just c)

forget :: Location -> State Graph [State Graph (Maybe Coord)]
forget k = do
  Graph m <- get
  put $ Graph (M.insert k [] m)
  pure $ m M.! k

resolve :: Location -> State Graph (Maybe Coord)
resolve k = do
  Graph g <- get
  traceM $ "resolving " ++ k
  let options = g M.! k
  case options of
    [] -> traceM "black hole"
    [_] -> traceM "one option"
    (_:_) -> traceM "multiple options"
  attempts <- sequenceA options
  pure $ listToMaybe . catMaybes $ attempts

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
