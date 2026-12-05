{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Control.Arrow ((&&&))
import qualified Data.IntMap.Strict as M
import qualified Data.IntSet as S

type Input = M.IntMap S.IntSet

part1 :: Input -> Int
part1 forest = sum . map squaresInRow . M.assocs $ forest
  where squaresInRow (y, trees) = sum . map squaresHere . S.elems $ trees
          where squaresHere x = length . filter present . S.toList $ treesToTheRight
                  where (_, treesToTheRight) = S.split x trees
                        present x' = all planted [(y', x), (y', x')]
                          where y' = y + (x' - x)
        planted (y, x) = S.member x $ M.findWithDefault S.empty y forest

part2 :: Input -> ()
part2 = const ()

prepare :: String -> Input
prepare i = M.fromList $ zipWith row (lines i) [0..]
  where row r y = (y, mconcat $ zipWith cell r [0..])
        cell '.' _ = S.empty
        cell '#' x = S.singleton x
        cell c _ = error $ "unexpected " ++ [c]

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
