{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Arrow ((&&&))
import Control.Monad (replicateM, guard)
import Data.Char (intToDigit)
import Data.Maybe (fromMaybe)
import qualified Data.IntSet as S
import Numeric (showOct)

import Text.Regex.Applicative (RE, (=~), some, (<|>), asum)
import Text.Regex.Applicative.Common (decimal)

type Button = Int -> Int
type Input = [Button]

part1 :: Input -> Int
part1 bs = sum . S.elems . S.fromList $ do
  buttons <- replicateM 3 bs
  pure $ foldl' (flip ($)) 0 buttons

part2 :: Input -> Int
part2 bs = sum . S.elems $ go S.empty (S.singleton 0)
  where go visited open = case S.maxView open of
          Nothing -> visited
          Just (n, open') | S.member n visited -> go visited open'
                          | otherwise -> go (S.insert n visited) open''
            where open'' = open' <> reachables
                  reachables = S.fromList $ do
                    b <- bs
                    let n' = b n
                    guard $ n' < 10000
                    guard $ n' `S.notMember` visited
                    pure n'

prepare :: String -> Input
prepare = fromMaybe (error "no parse") . (=~ input)
  where input = some (button <* whitespace)
        whitespace = some (" " <|> "\n")
        button = "[" *> function <* "]"
        function = asum [ append
                        , multiply
                        , divide
                        , replace
                        , oct
                        , bksp
                        ]

append, multiply, divide, replace, oct, bksp :: RE Char Button
append = go <$> decimal
  where go amt = let suffix = show amt
                 in \case
          0 -> amt
          x -> read (show x ++ suffix)
multiply = (*) <$> ("*" *> decimal)
divide = go <$> ("/" *> decimal)
  where go divisor dividend = dividend `div` divisor
replace = go <$> (decimal <* "->") <*> decimal
  where go from to = apply
          where apply x = read $ map adjust (show x)
                old = intToDigit from
                new = intToDigit to
                adjust d | d == old = new
                         | otherwise = d
oct = go <$ "oct"
  where go x = read $ showOct x ""
bksp = go <$ "bksp"
  where go x = x `div` 10

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
