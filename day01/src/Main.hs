{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Control.Arrow ((&&&))
import qualified Data.Heap as H
import qualified Data.Map as M
import Data.Foldable (toList)
import Data.Ord (Down(..))
import Data.Functor.Identity (Identity(..))

type ID = Int

type Input = [ID]

solve :: Ord (t Int) => (Int -> t Int) -> Input -> Int
solve lift ids = product . fmap H.payload . take 3 . toList $ h
  where h = H.fromList $ do
          (i, count) <- M.assocs m
          pure $ H.Entry (lift count) i
        m = M.fromListWith (+) $ do
          i <- ids
          pure (i, 1)

part1 :: Input -> Int
part1 = solve Down

part2 :: Input -> Int
part2 = solve Identity

prepare :: String -> Input
prepare = map read . lines

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
