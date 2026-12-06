{-# LANGUAGE PostfixOperators #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Control.Arrow ((&&&))
import Data.List (transpose)
import Data.List.Split (chunksOf)
import Data.List.Infinite ((...))
import qualified Data.List.Infinite as Inf

type Color = Char
type Barcode = [Color]
type Input = [Barcode]

printableIn :: Barcode -> Int -> Bool
b `printableIn` n = let chunks = chunksOf n b
                        repetitions = transpose chunks
                    in all singleColor repetitions
  where singleColor [] = True
        singleColor ('?':b) = singleColor b
        singleColor (c:b) = all (`elem` ['?',c]) b

shortestPrintable :: Barcode -> Int
shortestPrintable b = Inf.head . Inf.filter (b `printableIn`) $ (1...)

part1 :: Input -> Int
part1 = sum . map shortestPrintable

part2 :: Input -> Int
part2 = shortestPrintable . concat

prepare :: String -> Input
prepare = lines

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
