{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Control.Arrow ((&&&))
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Set as S

type Input = IM.IntMap IS.IntSet

part1 :: Input -> Int
part1 forest = sum . map squaresInRow . IM.assocs $ forest
  where squaresInRow (y, trees) = sum . map squaresHere . IS.elems $ trees
          where squaresHere x = length . filter present . IS.toList $ treesToTheRight
                  where (_, treesToTheRight) = IS.split x trees
                        present x' = all planted [(y', x), (y', x')]
                          where y' = y + (x' - x)
        planted (y, x) = IS.member x $ IM.findWithDefault IS.empty y forest

part2 :: Input -> Int
part2 input = sum . map squaresHere . S.toList $ forest
  where forest = S.fromList $ do
          (y, row) <- IM.assocs input
          x <- IS.toList row
          pure (y, x)
        squaresHere (y, x) = length . filter present $ S.toList forest
          where present (y', x') | x' <= x || y' < y = False
                                 | otherwise = planted (y + dy, x + dx) && planted (y' + dy, x' + dx)
                  where dy = x' - x
                        dx = y - y'
        planted = (`S.member` forest)

prepare :: String -> Input
prepare i = IM.fromList $ zipWith row (lines i) [0..]
  where row r y = (y, mconcat $ zipWith cell r [0..])
        cell '.' _ = IS.empty
        cell '#' x = IS.singleton x
        cell c _ = error $ "unexpected " ++ [c]

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
