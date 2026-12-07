{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Arrow ((&&&))
import Control.Monad (guard)
import qualified Data.IntMap as IM
import qualified Data.Map as M
import qualified Data.IntSet as IS
import qualified Data.Set as S
import Data.Maybe (fromMaybe)

import Text.Regex.Applicative ((=~), many, some)
import Text.Regex.Applicative.Common (decimal)

type ID = Int
data ManualLine = ManualLine ID [ID] deriving Show
type Input = IM.IntMap IS.IntSet

bft :: Ord n => (n -> [n]) -> n -> M.Map n Int
bft neighbors start = go 0 M.empty (S.singleton start)
  where go dist seen frontier = case unvisited of
                                  [] -> seen
                                  nexts -> go
                                           (dist + 1)
                                           (foldl' visit seen nexts)
                                           (foldMap (S.fromList . neighbors) nexts)
          where unvisited = filter (`M.notMember` seen) . S.toList $ frontier
                visit paths n = M.insert n dist paths

allSame :: Eq a => [a] -> Bool
allSame [] = True
allSame (x:xs) = all (== x) xs

part1 :: Input -> ID
part1 input = let neighbors n = IS.toList (input IM.! n)
                  nodes = IM.assocs input
                  corners = map fst . filter ((== 2) . IS.size . snd) $ nodes
                  costs = map (bft neighbors) corners
                  centers = do
                    node <- map fst nodes
                    let cornerCosts = do
                          graph <- costs
                          pure (graph M.! node)
                    guard $ allSame cornerCosts
                    pure node
              in case centers of
                   [x] -> x
                   xs -> error (show xs)


part2 :: Input -> ()
part2 = const ()

prepare :: String -> Input
prepare input = IM.fromListWith (<>) $ do
  ManualLine src dsts <- manualLines
  dst <- dsts
  [(src, IS.singleton dst), (dst, IS.singleton src)]
  where manualLines = fromMaybe (error "no parse") $ input =~ manual
        manual = some (manualLine <* "\n")
        manualLine = ManualLine <$> (decimal <* "-") <*> ((:) <$> decimal <*> many ("," *> decimal))

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
