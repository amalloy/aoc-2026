{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Control.Arrow ((&&&))
import qualified Data.Heap as H
import qualified Data.Map as M
import Data.Foldable (toList)
import Data.Ord (Down(..))

type ID = Int

type Input = [ID]

part1 :: Input -> Int
part1 ids = product . fmap H.payload . take 3 . toList $ h
  where h :: H.Heap (H.Entry (Down Int) ID)
        h = H.fromList $ do
          (i, count) <- M.assocs m
          pure $ H.Entry (Down count) i
        m :: M.Map ID Int
        m = M.fromListWith (+) $ do
          i <- ids
          pure (i, 1)

part2 :: Input -> ()
part2 = const ()

prepare :: String -> Input
prepare = map read . lines

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
